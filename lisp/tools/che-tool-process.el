;;; che-tool-process.el --- Typed process tools for Agents -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Agent-visible process execution accepts only the closed process-plan grammar.
;; The plan is normalized before approval, then every stage is executed through
;; the durable execution backend.  Human `!' commands remain a separate UI path.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'che-execution)
(require 'che-files)
(require 'che-process-plan)
(require 'che-tool-forge)

(declare-function che-approval-local-execution-p "che-approval"
                  (&optional session))

(defgroup che-tool-process nil
  "Typed Agent process execution."
  :group 'chat)

(defcustom che-tool-process-preview-max-chars 12000
  "Maximum stdout or stderr preview returned for one process stage."
  :type 'integer
  :group 'che-tool-process)

(defcustom che-tool-process-spill-max-bytes (* 32 1024 1024)
  "Maximum bytes written to one stage's spill file.

Truncated output stays reachable by reading the spill file, so the file has to
be bounded: past this the marker stops promising more."
  :type 'integer
  :group 'che-tool-process)

(defcustom che-tool-process-file-max-bytes (* 8 1024 1024)
  "Maximum bytes accepted from stdin or one redirected output stream."
  :type 'integer
  :group 'che-tool-process)

(defun che-tool-process--symbolize-object (value)
  "Recursively convert JSON object keys in VALUE to symbols."
  (cond
   ((hash-table-p value)
    (let (result)
      (maphash (lambda (key item)
                 (push (cons (intern (format "%s" key))
                             (che-tool-process--symbolize-object item))
                       result))
               value)
      (nreverse result)))
   ((vectorp value)
    (mapcar #'che-tool-process--symbolize-object (append value nil)))
   ((and (listp value)
         (seq-every-p (lambda (entry)
                        (and (consp entry)
                             (or (symbolp (car entry))
                                 (stringp (car entry)))))
                      value))
    (mapcar (lambda (entry)
              (cons (if (symbolp (car entry))
                        (car entry)
                      (intern (format "%s" (car entry))))
                    (che-tool-process--symbolize-object (cdr entry))))
            value))
   ((listp value)
    (mapcar #'che-tool-process--symbolize-object value))
   (t value)))

(defun che-tool-process--raw-operation (call)
  "Return CALL arguments as a process-plan object."
  (let ((obj (che-tool-process--symbolize-object (plist-get call :arguments)))
        (tool-name (plist-get call :name)))
    (if (and (listp obj)
             (stringp tool-name)
             (member tool-name '("process_run" "process_pipeline"))
             (null (alist-get 'operation obj)))
        (cons (cons 'operation tool-name) obj)
      obj)))

(defun che-tool-process--normalized-plan (call)
  "Return the normalized process plan represented by CALL."
  (let* ((arguments (plist-get call :arguments))
         (prepared (or (cdr (assoc "__normalized_plan" arguments))
                       (cdr (assq '__normalized_plan arguments)))))
    (or prepared
        (che-process-plan-normalize (che-tool-process--raw-operation call)))))

(defun che-tool-process--effect-paths (plan mode)
  "Return PLAN paths for MODE, either `read' or `write'."
  (alist-get (if (eq mode 'write) 'writes 'reads)
             (alist-get 'effectPlan plan)))

(defun che-tool-process--validate-boundary (plan)
  "Validate every directory and resource in PLAN against the session boundary."
  (dolist (stage (alist-get 'stages plan))
    (che-files--safe-path-p (alist-get 'directory stage)))
  (dolist (path (append (che-tool-process--effect-paths plan 'read)
                        (che-tool-process--effect-paths plan 'write)))
    (che-files--safe-path-p path))
  plan)

(defun che-tool-process--approval-required-p (call)
  "Require exact approval when CALL cannot use the Session file boundary."
  (condition-case nil
      (progn
        (che-tool-process--validate-boundary
         (che-tool-process--normalized-plan call))
        nil)
    (error t)))

(defun che-tool-process--prepare (tool call)
  "Normalize CALL and derive a precise approval TOOL from TOOL."
  (let* ((plan (che-tool-process--normalized-plan call))
         (expected (symbol-name (che-forged-tool-id tool)))
         (operation (alist-get 'operation plan)))
    (unless (equal expected operation)
      (error "Tool %s cannot execute operation %s" expected operation))
    (let ((derived (copy-che-forged-tool tool)))
      (setf (che-forged-tool-effects derived)
            (if (che-tool-process--effect-paths plan 'write)
                '(read write)
              '(read))
            (che-forged-tool-parameters derived)
            '((:name "__normalized_plan" :type "object" :required t)))
      (list :tool derived
            :call (list :id (plist-get call :id)
                        :name expected
                        :arguments `(("__normalized_plan" . ,plan)))))))

(defun che-tool-process-call-write-paths (call)
  "Return precise write paths declared by process CALL."
  (copy-sequence
   (or (che-tool-process--effect-paths
        (che-tool-process--normalized-plan call) 'write)
       nil)))

(defun che-tool-process-call-paths (call)
  "Return every directory and filesystem path declared by process CALL."
  (let ((plan (che-tool-process--normalized-plan call)))
    (delete-dups
     (append
      (mapcar (lambda (stage) (alist-get 'directory stage))
              (alist-get 'stages plan))
      (copy-sequence (che-tool-process--effect-paths plan 'read))
      (copy-sequence (che-tool-process--effect-paths plan 'write))))))

(defun che-tool-process--resources (call)
  "Return scheduler resource accesses for process CALL."
  (let ((plan (che-tool-process--normalized-plan call))
        accesses)
    (dolist (path (che-tool-process--effect-paths plan 'read))
      (push (list :resource (concat "path:" path) :mode 'read) accesses))
    (dolist (path (che-tool-process--effect-paths plan 'write))
      (push (list :resource (concat "path:" path)
                  :mode 'write :exclusive t)
            accesses))
    (nreverse accesses)))

(defun che-tool-process--schema-parameters (operation)
  "Return forged-tool parameters for process OPERATION."
  (let* ((schema (che-process-plan-json-schema operation))
         (properties (alist-get 'properties schema))
         (required (alist-get 'required schema)))
    (mapcar
     (lambda (entry)
       (let ((name (symbol-name (car entry)))
             (property-schema (cdr entry)))
         (list :name name
               :type (or (alist-get 'type property-schema) "string")
               :schema property-schema
               :required (and (member name required) t))))
     properties)))

(defun che-tool-process--environment (keys)
  "Return current process environment entries named by KEYS."
  (seq-filter
   (lambda (entry)
     (seq-some (lambda (key) (string-prefix-p (concat key "=") entry)) keys))
   process-environment))

(defun che-tool-process--path-root (path)
  "Return an existing directory root that contains PATH."
  (let* ((expanded (expand-file-name path))
         (parent (file-name-directory expanded))
         (scratch-root (expand-file-name "scratch/" (expand-file-name "~/.che/"))))
    (when (and parent
               (not (file-directory-p parent))
               (string-prefix-p scratch-root parent))
      (ignore-errors (make-directory parent t)))
    (cond
     ((file-directory-p expanded) (file-truename expanded))
     ((and parent (file-directory-p parent))
      (file-truename parent))
     (t (error "Parent directory does not exist for process resource: %s" path)))))

(defun che-tool-process--stage-roots (stage mode)
  "Return execution roots for STAGE and MODE."
  (let* ((paths (copy-sequence (or (alist-get mode stage) nil)))
         (handle-fields (if (eq mode 'writes) '(stdout stderr) '(stdin))))
    (dolist (field handle-fields)
      (when-let ((handle (alist-get field stage)))
        (push (alist-get 'path handle) paths)))
    (delete-dups
     (mapcar #'che-tool-process--path-root
             (cons (alist-get 'directory stage) paths)))))

(defun che-tool-process--append-preview (current chunk)
  "Return the bounded preview of CURRENT plus CHUNK.

Both ends are kept.  A command's error, its exit banner and the path of the
file its full output was spilled into are at the end, so a head-only preview
hid exactly the lines that explained what had happened."
  (let* ((text (concat current chunk))
         (limit che-tool-process-preview-max-chars))
    (if (<= (length text) limit)
        text
      (let* ((head (max 1 (floor (* limit 0.6))))
             (tail (max 1 (- limit head))))
        (concat (substring text 0 head)
                (substring text (- (length text) tail)))))))

(defun che-tool-process--spill-create (head chunk)
  "Create a spill file holding HEAD plus CHUNK and return (PATH . BYTES)."
  (let ((file (make-temp-file "che-process-output-" nil ".log"))
        (coding-system-for-write 'no-conversion))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert head chunk)
      (write-region (point-min) (point-max) file nil 'silent))
    (cons file (+ (length head) (length chunk)))))

(defun che-tool-process--spill-append (spill chunk)
  "Append CHUNK to SPILL while it fits and return the updated SPILL."
  (if (or (null spill)
          (>= (cdr spill) che-tool-process-spill-max-bytes))
      spill
    (let ((coding-system-for-write 'no-conversion))
      (append-to-file chunk nil (car spill)))
    (cons (car spill) (+ (cdr spill) (length chunk)))))

(defun che-tool-process--spill-path (spill handle)
  "Return the file holding a truncated stream: SPILL, else HANDLE's path."
  (or (car-safe spill) (alist-get 'path handle)))

(defun che-tool-process--decode-output (bytes truncated &optional spill)
  "Decode output BYTES and append a marker when TRUNCATED.

SPILL, when non-nil, is a file holding the whole stream, so the marker tells
the model where to look instead of only that something is missing."
  (concat (replace-regexp-in-string
           "[\x3fff80-\x3fffff]"
           (lambda (raw) (format "\\x%02x" (logand (aref raw 0) 255)))
           (decode-coding-string bytes 'utf-8 t) t t)
          (when truncated
            (if spill
                (format (concat "\n... [output preview truncated: the middle of this"
                                " stream is omitted; full output saved to %s]")
                        spill)
              "\n... [output preview truncated]"))))

(defun che-tool-process--write-output (handle chunks)
  "Write CHUNKS to explicit output HANDLE."
  (when handle
    (let ((path (alist-get 'path handle))
          (appendp (equal (alist-get 'mode handle) "append"))
          (coding-system-for-write 'no-conversion))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (dolist (chunk (nreverse chunks)) (insert chunk))
        (write-region (point-min) (point-max) path appendp 'silent)))))

(defun che-tool-process--send-input (process handle)
  "Send explicit input HANDLE to PROCESS, followed by EOF."
  (when handle
    (let* ((path (alist-get 'path handle))
           (size (file-attribute-size (file-attributes path))))
      (when (> size che-tool-process-file-max-bytes)
        (error "Process stdin exceeds %d bytes: %s"
               che-tool-process-file-max-bytes path))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally path)
        (process-send-region process (point-min) (point-max)))))
  ;; A no-input command may exit while durable startup is being acknowledged.
  ;; Its exit/output are settled by the sentinel, not by an EOF write.
  (when (or handle (process-live-p process))
    (condition-case err
        (process-send-eof process)
      (error
       (when (or handle (process-live-p process))
         (signal (car err) (cdr err)))))))

(defun che-tool-process--snapshot-id ()
  "Return the active capability snapshot id, when present."
  (let ((snapshot (plist-get che-execution-current-context
                             :capability-snapshot)))
    (and snapshot
         (fboundp 'che-run-capability-snapshot-id)
         (che-run-capability-snapshot-id snapshot))))

(defun che-tool-process--local-execution-p ()
  "Return non-nil when this exact process call uses the normal host environment."
  (and (fboundp 'che-approval-local-execution-p)
       (che-approval-local-execution-p
        (and (boundp 'che-tool-caller-current-session)
             che-tool-caller-current-session))))

(defun che-tool-process--stage-request (plan stage index)
  "Build a durable execution request for STAGE in PLAN at INDEX."
  (let* ((local (che-tool-process--local-execution-p))
         (writes (che-tool-process--stage-roots stage 'writes))
         (write-roots (and (or (alist-get 'writes stage)
                               (alist-get 'stdout stage)
                               (alist-get 'stderr stage))
                           writes))
         (read-roots (delete-dups
                      (append (che-tool-process--stage-roots stage 'reads)
                              write-roots)))
         (policy (if local 'local (if write-roots 'build 'inspect))))
    (che-execution-request-from-context
     (cons (alist-get 'executable stage) (alist-get 'argv stage))
     :backend (if local 'local (che-execution-backend-for-policy policy))
     :directory (alist-get 'directory stage)
     :environment (if local
                      (copy-sequence process-environment)
                    (che-tool-process--environment
                     (alist-get 'environmentKeys stage)))
     :environment-keys (alist-get 'environmentKeys stage)
     :timeout (/ (alist-get 'timeoutMs stage) 1000.0)
     :idempotency (if write-roots 'non-idempotent 'read-only)
     :policy policy
     :read-roots read-roots
     :write-roots write-roots
     :network nil
     :require-process-tree-cleanup t
     :metadata `((kind . "typed-process-stage")
                 (operation . ,(alist-get 'operation plan))
                 (operationDigest . ,(alist-get 'digest plan))
                 (stageId . ,(or (alist-get 'id stage)
                                 (format "stage-%d" index)))
                 (stageIndex . ,index)
                 (capabilitySnapshotId . ,(che-tool-process--snapshot-id))))))

(defun che-tool-process--run-async (arguments success error-callback)
  "Execute normalized process plan from ARGUMENTS asynchronously."
  (let* ((plan (car arguments))
         (stages (alist-get 'stages plan))
         (count (length stages))
         (records (make-vector count nil))
         (processes (make-vector count nil))
         (stage-ended (make-vector count nil))
         (stderr-processes (make-vector count nil))
         (stdout-previews (make-vector count ""))
         (stderr-previews (make-vector count ""))
         (stdout-truncated (make-vector count nil))
         (stderr-truncated (make-vector count nil))
         (stdout-files (make-vector count nil))
         (stderr-files (make-vector count nil))
         (stdout-sizes (make-vector count 0))
         (stderr-sizes (make-vector count 0))
         ;; One spill file per stage and stream: the whole output stays
         ;; reachable while the preview stays bounded.
         (stdout-spills (make-vector count nil))
         (stderr-spills (make-vector count nil))
         (stdout-spill-heads (make-vector count ""))
         (stderr-spill-heads (make-vector count ""))
         (remaining count)
         (cancelled nil)
         (finished nil)
         failure)
    ;; Preparation must be able to present the complete proposed plan for an
    ;; approval decision.  Once that decision is known, automatic rule paths
    ;; still enforce the session boundary while explicit consent runs exactly
    ;; as it would in the user's normal shell environment.
    (unless (che-tool-process--local-execution-p)
      (when (bound-and-true-p che-tool-caller-current-session)
        (che-tool-process--validate-boundary plan)))
    (cl-labels
        ((cleanup-pipes
          ()
          (dotimes (i count)
            (when-let ((pipe (aref stderr-processes i)))
              (when (process-live-p pipe) (delete-process pipe)))))
         (cancel-all
          (reason)
          (unless finished
            (setq cancelled t finished t failure (or failure reason))
            (unwind-protect
                (dotimes (i count)
                  (when-let* ((record (aref records i)))
                    (when (che-execution-live-p record)
                      (che-execution-cancel record reason))))
              (cleanup-pipes))
            (funcall error-callback failure)))
         (capture
          (index stream chunk redirected)
          (let* ((previews (if (eq stream 'stdout)
                               stdout-previews stderr-previews))
                 (truncated (if (eq stream 'stdout)
                                stdout-truncated stderr-truncated))
                 (files (if (eq stream 'stdout) stdout-files stderr-files))
                 (sizes (if (eq stream 'stdout) stdout-sizes stderr-sizes))
                 (spills (if (eq stream 'stdout) stdout-spills stderr-spills))
                 (spill-heads (if (eq stream 'stdout)
                                  stdout-spill-heads stderr-spill-heads))
                 (old-preview (aref previews index))
                 (new-preview (che-tool-process--append-preview
                               old-preview chunk)))
            (aset previews index new-preview)
            (when (< (length new-preview) (+ (length old-preview) (length chunk)))
              (aset truncated index t)
              ;; The head was kept whole until this chunk overflowed, so it
              ;; plus this chunk starts a file holding the entire stream.
              (unless redirected
                (aset spills index
                      (if-let* ((spill (aref spills index)))
                          (che-tool-process--spill-append spill chunk)
                        (che-tool-process--spill-create
                         (aref spill-heads index) chunk)))))
            (unless (aref truncated index)
              (aset spill-heads index
                    (concat (aref spill-heads index) chunk)))
            (when redirected
              (let ((size (+ (aref sizes index) (length chunk))))
                (aset sizes index size)
                (if (> size che-tool-process-file-max-bytes)
                    (progn
                      (setq failure
                            (format "Redirected %s exceeds %d bytes at stage %d"
                                    stream che-tool-process-file-max-bytes index))
                      (run-at-time 0 nil #'cancel-all failure))
                  (aset files index (cons chunk (aref files index))))))))
         (stage-result
          (index)
          (let* ((record (aref records index))
                 (request (che-execution-record-request record))
                 (stage (nth index stages)))
            `((id . ,(or (alist-get 'id stage) (format "stage-%d" index)))
              (executionId . ,(che-execution-record-id record))
              (status . ,(symbol-name (che-execution-record-status record)))
              (exitCode . ,(plist-get (car (last (che-execution-record-attempts record)))
                                      :exit-code))
              (command . ,(che-execution-request-command request))
              (stdout . ,(che-tool-process--decode-output
                           (aref stdout-previews index)
                           (aref stdout-truncated index)
                           (che-tool-process--spill-path
                            (aref stdout-spills index)
                            (alist-get 'stdout stage))))
              (stderr . ,(che-tool-process--decode-output
                           (aref stderr-previews index)
                           (aref stderr-truncated index)
                           (che-tool-process--spill-path
                            (aref stderr-spills index)
                            (alist-get 'stderr stage)))))))
         (complete
          ()
          (when (and (zerop remaining) (not finished))
            (setq finished t)
            (condition-case err
                (progn
                  (unless failure
                    (dotimes (i count)
                      (let ((stage (nth i stages)))
                        (che-tool-process--write-output
                         (alist-get 'stdout stage) (aref stdout-files i))
                        (che-tool-process--write-output
                         (alist-get 'stderr stage) (aref stderr-files i)))))
                  (let ((results
                         (cl-loop for i below count collect (stage-result i))))
                    (if (or failure
                            (seq-some
                             (lambda (record)
                               (not (eq (che-execution-record-status record)
                                        'completed)))
                             (append records nil)))
                        (funcall error-callback
                                 (or failure
                                     (format "Typed process failed: %S" results)))
                      (funcall success
                               `((operation . ,(alist-get 'operation plan))
                                 (digest . ,(alist-get 'digest plan))
                                 (stages . ,results))))))
              (error (funcall error-callback (error-message-string err))))
            (cleanup-pipes)))
         (stage-sentinel
          (index process _event)
          (when (and (not (process-live-p process))
                     (not (aref stage-ended index)))
            (aset stage-ended index t)
            (unless finished
              (when (< index (1- count))
                (let ((next (aref processes (1+ index))))
                  (when (process-live-p next) (process-send-eof next))))
              (cl-decf remaining)
              (complete))))
         (start-stage
          (index)
          (unless (or finished cancelled)
            (let* ((stage (nth index stages))
                   (stdout-handle (alist-get 'stdout stage))
                   (stderr-handle (alist-get 'stderr stage))
                   (stderr-process
                    (make-pipe-process
                     :name (format "che-process-stderr-%s-%d"
                                   (alist-get 'digest plan) index)
                     :noquery t :coding '(no-conversion . no-conversion)
                     :filter (lambda (_process chunk)
                               (unless finished
                                 (capture index 'stderr chunk stderr-handle))))))
              (aset stderr-processes index stderr-process)
              (aset records index
                    (che-execution-start
                     (che-tool-process--stage-request plan stage index)
                     :name (format "che-process-%s-%d" (alist-get 'digest plan) index)
                     :stderr stderr-process :coding '(no-conversion . no-conversion)
                     :on-error (lambda (record reason)
                                 (aset records index record)
                                 (cancel-all reason))
                     :on-start
                     (lambda (record process)
                       (aset records index record)
                       (aset processes index process)
                       (if (or finished cancelled)
                           (che-execution-cancel record "pipeline already settled")
                         (condition-case err
                             (if (> index 0)
                                 (start-stage (1- index))
                               (che-tool-process--send-input
                                process (alist-get 'stdin (car stages))))
                           (error (cancel-all (error-message-string err))))))
                     :filter
                     (lambda (_process chunk)
                       (unless finished
                         (capture index 'stdout chunk stdout-handle)
                         (when (< index (1- count))
                           (let ((next (aref processes (1+ index))))
                             (when (process-live-p next)
                               (condition-case err
                                   (process-send-string next chunk)
                                 (error
                                  (setq failure
                                        (format "Pipeline forwarding failed at stage %d: %s"
                                                index (error-message-string err)))
                                  (run-at-time 0 nil #'cancel-all failure))))))))
                     :sentinel (lambda (process event)
                                 (stage-sentinel index process event))))))))
      (condition-case err
          (start-stage (1- count))
        (error (cancel-all (error-message-string err))))
      (list :cancel (lambda () (cancel-all "typed process cancelled"))
            :records records))))

(defun che-tool-process-register-built-in-tools ()
  "Register the Agent-visible typed process tools."
  (dolist (spec '((process_run "Process Run"
                   "Run an installed executable, including CLI tools not represented by built-in functions. Discover a program with executable=which and argv=[program], or read its --help; missing functions do not imply missing external capabilities. Normal effect, approval and backend policy still applies. Set operation=process_run. argv contains arguments only: executable=git, argv=[status,--short], never [git,status,--short]. Declare directory, timeoutMs and resources; no shell command strings.")
                  (process_pipeline "Process Pipeline"
                   "Run a linear typed stdout-to-stdin process pipeline.")))
    (let ((id (nth 0 spec)))
      (che-tool-forge-register
       (make-che-forged-tool
        :id id
        :name (nth 1 spec)
        :description (nth 2 spec)
        :language 'elisp
        :parameters (che-tool-process--schema-parameters id)
        :owner 'process
        :sensitivity 'project
        :effects '(read)
        :approval-predicate #'che-tool-process--approval-required-p
        :prepare-function #'che-tool-process--prepare
        :async-function #'che-tool-process--run-async
        :resource-function #'che-tool-process--resources
        :is-active t)))))

(che-tool-process-register-built-in-tools)

(provide 'che-tool-process)
;;; che-tool-process.el ends here
