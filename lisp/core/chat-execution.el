;;; chat-execution.el --- Execution backend contract -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Durable execution requests and attempts are separate from live Emacs
;; process objects.  Loading records can mark stale work interrupted, but it
;; never starts a process or repeats an external effect.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'chat-authorization)
(require 'chat-event)

(defgroup chat-execution nil
  "Execution backend requests and attempts."
  :group 'chat)

(defconst chat-execution-idempotency-classes
  '(read-only idempotent non-idempotent)
  "Retry classifications understood by the execution runtime.")

(defconst chat-execution-record-statuses
  '(queued running completed failed canceled timed-out interrupted)
  "Closed set of durable execution record states.")

(defconst chat-execution-attempt-statuses
  '(running completed failed canceled timed-out interrupted)
  "Closed set of durable execution attempt states.")

(defcustom chat-execution-directory
  (expand-file-name "executions/" (expand-file-name "~/.chat/"))
  "Directory containing durable execution records."
  :type 'directory
  :group 'chat-execution)

(defcustom chat-execution-auto-save t
  "When non-nil, persist execution records after every transition."
  :type 'boolean
  :group 'chat-execution)

(define-error 'chat-execution-invalid-request "Invalid execution request")
(define-error 'chat-execution-unknown-backend "Unknown execution backend")
(define-error 'chat-execution-renewal-required
  "Renewed permission is required before retry")
(define-error 'chat-execution-capability-unavailable
  "Execution backend cannot satisfy the requested policy")
(define-error 'chat-execution-network-authorization-required
  "Networked execution requires a fresh approval")

(cl-defstruct
    (chat-execution-request
     (:constructor chat-execution-request-create
                   (&key id (backend 'local) command directory environment
                         session-id turn-id task-id parent-id
                         (idempotency 'non-idempotent) timeout metadata
                         (policy 'local) read-roots write-roots network
                         environment-keys require-process-tree-cleanup
                         network-authorization-id)))
  "One backend-neutral execution request."
  id backend command directory environment
  session-id turn-id task-id parent-id idempotency timeout metadata
  policy read-roots write-roots network environment-keys
  require-process-tree-cleanup network-authorization-id)

(cl-defstruct
    (chat-execution-record
     (:constructor chat-execution-record-create
                   (&key id request (status 'queued) attempts
                         created-at updated-at native-handle)))
  "Durable execution state plus an optional live backend handle."
  id request status attempts created-at updated-at native-handle)

(cl-defstruct
    (chat-execution-capabilities
     (:constructor chat-execution-capabilities-create
                   (&key filesystem network environment timeout
                         process-tree-cleanup platform availability)))
  "Measured facts exposed by one execution backend."
  filesystem network environment timeout process-tree-cleanup platform
  availability)

(cl-defstruct
    (chat-execution-backend
     (:constructor chat-execution-backend-create
                   (&key id capabilities start-function cancel-function
                         live-p-function)))
  "One backend implementation registered with the runtime."
  id capabilities start-function cancel-function live-p-function)

(defvar chat-execution--backends (make-hash-table :test 'eq)
  "Registered execution backends by symbol.")

(defvar chat-execution--records (make-hash-table :test 'equal)
  "Execution records by stable request ID.")

(defvar chat-execution--id-sequence 0
  "Process-local suffix for execution IDs created in one millisecond.")

(defvar chat-execution-current-context nil
  "Dynamically bound session, Turn, task and parent execution correlation.")

(defvar chat-execution--network-authorizations (make-hash-table :test 'equal)
  "One-use network authorization records keyed by opaque ID.")

(defconst chat-execution-policy-ids
  '(local inspect network-inspect build networked-build)
  "Closed set of execution policies understood by the runtime.")

(defcustom chat-execution-restricted-environment-keys
  '("PATH" "HOME" "TMPDIR" "LANG" "LC_ALL" "LC_CTYPE" "TERM"
    "DEVELOPER_DIR" "SDKROOT")
  "Environment variables inherited by restricted execution by default."
  :type '(repeat string)
  :group 'chat-execution)

(cl-defun chat-execution-request-from-context
    (command &key id (backend 'local) directory environment
             session-id turn-id task-id parent-id
             (idempotency 'non-idempotent) timeout metadata
             (policy 'local) read-roots write-roots network
             environment-keys require-process-tree-cleanup
             network-authorization-id)
  "Create an execution request for COMMAND using the current correlation.

Explicit identity arguments take precedence over the dynamically bound
`chat-execution-current-context'.  This is the common adapter entry point for
tool, task and extension processes; callers must still classify IDEMPOTENCY."
  (let ((context chat-execution-current-context))
    (chat-execution-request-create
     :id id
     :backend backend
     :command command
     :directory directory
     :environment environment
     :session-id (or session-id (plist-get context :session-id))
     :turn-id (or turn-id (plist-get context :turn-id))
     :task-id (or task-id (plist-get context :task-id))
     :parent-id (or parent-id (plist-get context :parent-id))
     :idempotency idempotency
     :timeout timeout
     :metadata metadata
     :policy policy
     :read-roots read-roots
     :write-roots write-roots
     :network network
     :environment-keys environment-keys
     :require-process-tree-cleanup require-process-tree-cleanup
     :network-authorization-id network-authorization-id)))

(defun chat-execution--timestamp-ms ()
  "Return the current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun chat-execution-new-id ()
  "Return a fresh execution request ID."
  (format "execution-%d-%d"
          (chat-execution--timestamp-ms)
          (cl-incf chat-execution--id-sequence)))

(defun chat-execution--symbol (value label &optional allowed)
  "Return exact symbol VALUE for LABEL.
Strings are decoded without aliases.  When ALLOWED is non-nil, reject names
outside that closed set instead of interning or substituting a default."
  (let ((symbol
         (cond
          ((symbolp value) value)
          ((and (stringp value) (not (string-empty-p value)))
           (if allowed
               (seq-find (lambda (candidate)
                           (equal value (symbol-name candidate)))
                         allowed)
             (intern value))))))
    (unless (and symbol (or (null allowed) (memq symbol allowed)))
      (signal 'chat-execution-invalid-request (list label value)))
    symbol))

(defun chat-execution--canonical-root (path)
  "Return existing PATH as a canonical directory root."
  (unless (and (stringp path) (file-directory-p path))
    (signal 'chat-execution-invalid-request
            (list "execution root is not a directory" path)))
  (file-name-as-directory (file-truename (expand-file-name path))))

(defun chat-execution--canonical-roots (roots)
  "Return canonical, duplicate-free directory ROOTS."
  (delete-dups (mapcar #'chat-execution--canonical-root (or roots nil))))

(defun chat-execution--path-in-roots-p (path roots)
  "Return non-nil when canonical PATH is equal to or inside ROOTS."
  (let ((canonical (file-name-as-directory
                    (file-truename (expand-file-name path)))))
    (seq-some (lambda (root)
                (or (equal canonical root)
                    (file-in-directory-p canonical root)))
              roots)))

(defun chat-execution--backend-supports-policy-p (backend request)
  "Return non-nil when BACKEND can enforce REQUEST rather than approximate it."
  (let* ((policy (chat-execution-request-policy request))
         (facts (chat-execution-backend-capabilities backend)))
    (if (eq policy 'local)
        (eq (chat-execution-backend-id backend) 'local)
      (and (chat-execution-capabilities-p facts)
           (eq (chat-execution-capabilities-filesystem facts) 'scoped)
           (eq (chat-execution-capabilities-network facts) 'controlled)
           (eq (chat-execution-capabilities-environment facts) 'explicit)
           (chat-execution-capabilities-timeout facts)
           (or (not (chat-execution-request-require-process-tree-cleanup request))
               (chat-execution-capabilities-process-tree-cleanup facts))))))

(defun chat-execution--consume-network-authorization (request)
  "Consume and validate REQUEST's one-use network approval."
  (let* ((id (chat-execution-request-network-authorization-id request))
         (record (and id (gethash id chat-execution--network-authorizations)))
         (metadata (chat-execution-request-metadata request)))
    (setf (chat-execution-request-network-authorization-id request) nil)
    (when id
      (remhash id chat-execution--network-authorizations))
    (unless (and record
                 (equal (plist-get record :request-id)
                        (chat-execution-request-id request))
                 (equal (plist-get record :session-id)
                        (chat-execution-request-session-id request))
                 (equal (plist-get record :task-id)
                        (chat-execution-request-task-id request))
                 (equal (plist-get record :operation)
                        (alist-get 'operation metadata))
                 (equal (plist-get record :permission-evidence-id)
                        (alist-get 'permissionEvidenceId metadata))
                 (equal (plist-get record :resource-set-digest)
                        (alist-get 'approvalResourceSetDigest metadata))
                 (equal (plist-get record :command-plan-digest)
                        (alist-get 'approvalCommandPlanDigest metadata)))
      (signal 'chat-execution-network-authorization-required
              (list (chat-execution-request-id request))))
    t))

(defun chat-execution--discard-network-authorization (request)
  "Revoke REQUEST's unconsumed transient network authorization, if any."
  (when (chat-execution-request-p request)
    (let ((id (chat-execution-request-network-authorization-id request)))
      (setf (chat-execution-request-network-authorization-id request) nil)
      (when id
        (remhash id chat-execution--network-authorizations)))))

(defun chat-execution-prepare-request (request)
  "Normalize policy fields and prove that REQUEST's backend can enforce them."
  (let* ((policy (chat-execution--symbol
                  (chat-execution-request-policy request)
                  "policy" chat-execution-policy-ids))
         (backend (chat-execution-get-backend
                   (chat-execution-request-backend request)))
         (directory (or (chat-execution-request-directory request)
                        default-directory))
         (read-roots (chat-execution--canonical-roots
                      (or (chat-execution-request-read-roots request)
                          (and (not (eq policy 'local)) (list directory)))))
         (write-roots (chat-execution--canonical-roots
                       (or (chat-execution-request-write-roots request)
                           (and (memq policy '(build networked-build))
                                (list directory)))))
         (network (and (chat-execution-request-network request) t)))
    (unless (memq policy chat-execution-policy-ids)
      (signal 'chat-execution-invalid-request (list "policy" policy)))
    (when (and (memq policy '(inspect network-inspect)) write-roots)
      (signal 'chat-execution-invalid-request
              (list "inspection policy cannot write" policy write-roots)))
    (unless (eq network
                (and (memq policy '(network-inspect networked-build)) t))
      (signal 'chat-execution-invalid-request
              (list "network does not match policy" policy network)))
    (when (not (eq policy 'local))
      (unless (chat-execution--path-in-roots-p directory read-roots)
        (signal 'chat-execution-invalid-request
                (list "directory is outside read roots" directory)))
      (unless (seq-every-p
               (lambda (root) (chat-execution--path-in-roots-p root read-roots))
               write-roots)
        (signal 'chat-execution-invalid-request
                (list "write roots must be inside read roots" write-roots))))
    (setf (chat-execution-request-policy request) policy)
    (unless (chat-execution--backend-supports-policy-p backend request)
      (signal 'chat-execution-capability-unavailable
              (list (chat-execution-backend-id backend) policy)))
    (setf (chat-execution-request-directory request)
          (file-name-as-directory (file-truename (expand-file-name directory)))
          (chat-execution-request-read-roots request) read-roots
          (chat-execution-request-write-roots request) write-roots
          (chat-execution-request-network request) network
          (chat-execution-request-environment-keys request)
          (delete-dups
           (copy-sequence
            (or (chat-execution-request-environment-keys request)
                chat-execution-restricted-environment-keys))))
    (when network
      (chat-execution--consume-network-authorization request))
    request))

(defun chat-execution--validate-request (request)
  "Validate and return REQUEST."
  (unless (chat-execution-request-p request)
    (signal 'chat-execution-invalid-request (list request)))
  (let ((backend (chat-execution--symbol
                  (chat-execution-request-backend request) "backend"))
        (idempotency (chat-execution--symbol
                      (chat-execution-request-idempotency request)
                      "idempotency" chat-execution-idempotency-classes)))
    (unless (and (listp (chat-execution-request-command request))
                 (chat-execution-request-command request)
                 (cl-every #'stringp
                           (chat-execution-request-command request)))
      (signal 'chat-execution-invalid-request
              (list "command must be a nonempty argv list")))
    (unless (memq idempotency chat-execution-idempotency-classes)
      (signal 'chat-execution-invalid-request
              (list "idempotency" idempotency)))
    (unless (or (null (chat-execution-request-directory request))
                (stringp (chat-execution-request-directory request)))
      (signal 'chat-execution-invalid-request
              (list "directory" (chat-execution-request-directory request))))
    (unless (or (null (chat-execution-request-timeout request))
                (and (numberp (chat-execution-request-timeout request))
                     (> (chat-execution-request-timeout request) 0)))
      (signal 'chat-execution-invalid-request
              (list "timeout" (chat-execution-request-timeout request))))
    (setf (chat-execution-request-backend request) backend
          (chat-execution-request-idempotency request) idempotency)
    (unless (chat-execution-request-id request)
      (setf (chat-execution-request-id request) (chat-execution-new-id)))
    request))

(defun chat-execution-register-backend (backend)
  "Register BACKEND and return it."
  (unless (and (chat-execution-backend-p backend)
               (symbolp (chat-execution-backend-id backend))
               (chat-execution-capabilities-p
                (chat-execution-backend-capabilities backend))
               (functionp (chat-execution-backend-start-function backend)))
    (error "Invalid execution backend: %S" backend))
  (puthash (chat-execution-backend-id backend)
           backend chat-execution--backends)
  backend)

(defun chat-execution-backend-capability-data (id)
  "Return bounded public capability facts for backend ID."
  (let ((facts (chat-execution-backend-capabilities
                (chat-execution-get-backend id))))
    `((backend . ,(symbol-name id))
      (filesystem . ,(symbol-name
                       (chat-execution-capabilities-filesystem facts)))
      (network . ,(symbol-name
                    (chat-execution-capabilities-network facts)))
      (environment . ,(symbol-name
                        (chat-execution-capabilities-environment facts)))
      (timeout . ,(and (chat-execution-capabilities-timeout facts) t))
      (processTreeCleanup .
                          ,(and (chat-execution-capabilities-process-tree-cleanup
                                 facts)
                                t))
      (platform . ,(chat-execution-capabilities-platform facts))
      (availability . ,(chat-execution-capabilities-availability facts)))))

(defun chat-execution-backend-capability-snapshot ()
  "Return deterministic public facts for every installed backend."
  (let (backends)
    (maphash
     (lambda (id _backend)
       (push (chat-execution-backend-capability-data id) backends))
     chat-execution--backends)
    (sort backends
          (lambda (left right)
            (string< (alist-get 'backend left)
                     (alist-get 'backend right))))))

(defun chat-execution-claim-network-authorization (request receipt)
  "Claim exact approval RECEIPT for one networked REQUEST.

The outer tool approval is the only policy decision.  This function consumes
its transient receipt, binds the durable request to the same session, task and
typed operation, and mints one opaque request token.  `chat-execution-start'
consumes that token before any process starts; retries need a new outer call."
  (chat-authorization-consume-receipt receipt)
  (unless (and (memq (chat-execution-request-policy request)
                     '(network-inspect networked-build))
               (chat-execution-request-network request))
    (signal 'chat-execution-invalid-request
            (list "request is not a network policy")))
  (unless (chat-execution-request-id request)
    (setf (chat-execution-request-id request) (chat-execution-new-id)))
  (let* ((metadata (chat-execution-request-metadata request))
         (operation (alist-get 'operation metadata))
         (session-id (chat-execution-request-session-id request))
         (task-id (chat-execution-request-task-id request)))
    (unless (and (equal session-id
                        (chat-authorization-receipt-session-id receipt))
                 (equal task-id
                        (chat-authorization-receipt-task-id receipt))
                 (equal operation
                        (chat-authorization-receipt-operation receipt)))
      (signal 'chat-execution-invalid-request
              (list "network approval identity mismatch"
                    session-id task-id operation)))
    (setq metadata
          (append
           (list
            (cons 'permissionEvidenceId
                  (chat-authorization-receipt-decision-evidence-id receipt))
            (cons 'approvalReceiptId
                  (chat-authorization-receipt-id receipt))
            (cons 'approvalRepositoryId
                  (chat-authorization-receipt-repository-id receipt))
            (cons 'approvalResourceSetDigest
                  (chat-authorization-receipt-resource-set-digest receipt))
            (cons 'approvalCommandPlanDigest
                  (chat-authorization-receipt-command-plan-digest receipt)))
           (cl-remove-if
            (lambda (entry)
              (memq (car entry)
                    '(permissionEvidenceId approvalReceiptId
                      approvalRepositoryId approvalResourceSetDigest
                      approvalCommandPlanDigest)))
            metadata)))
    (setf (chat-execution-request-metadata request) metadata)
    (let ((id (format "network-authorization-%s-%d"
                      (chat-execution-request-id request)
                      (chat-execution--timestamp-ms))))
      (puthash
       id
       (list :request-id (chat-execution-request-id request)
             :session-id session-id
             :task-id task-id
             :operation operation
             :permission-evidence-id
             (chat-authorization-receipt-decision-evidence-id receipt)
             :resource-set-digest
             (chat-authorization-receipt-resource-set-digest receipt)
             :command-plan-digest
             (chat-authorization-receipt-command-plan-digest receipt))
       chat-execution--network-authorizations)
      (setf (chat-execution-request-network-authorization-id request) id)))
  request)

(defun chat-execution-get-backend (id)
  "Return registered backend ID or signal explicitly."
  (or (gethash id chat-execution--backends)
      (signal 'chat-execution-unknown-backend (list id))))

(defun chat-execution-backend-for-policy (policy)
  "Return an installed backend that enforces POLICY without fallback."
  (if (eq policy 'local)
      'local
    (let ((backend (gethash 'darwin-sandbox chat-execution--backends)))
      (if (and backend
               (equal (chat-execution-capabilities-availability
                       (chat-execution-backend-capabilities backend))
                      "available"))
          'darwin-sandbox
        (signal 'chat-execution-capability-unavailable (list policy))))))

(defun chat-execution--environment-keys (environment)
  "Return variable names from process ENVIRONMENT without their values."
  (delete-dups
   (delq nil
         (mapcar (lambda (entry)
                   (and (stringp entry)
                        (car (split-string entry "=" t))))
                 environment))))

(defconst chat-execution--request-json-keys
  '(id backend command directory suppliedEnvironmentKeys sessionId turnId taskId
    parentId idempotency timeout policy readRoots writeRoots network
    environmentKeys requireProcessTreeCleanup metadata)
  "Exact fields in one durable execution request.")

(defconst chat-execution--attempt-json-keys
  '(number status startedAt endedAt exitCode reason)
  "Exact fields in one durable execution attempt.")

(defconst chat-execution--record-json-keys
  '(id status createdAt updatedAt request attempts)
  "Exact fields in one durable execution record.")

(defconst chat-execution--state-json-keys '(records)
  "Exact fields in the durable execution state root.")

(defun chat-execution--assert-json-keys (data expected label)
  "Require DATA to contain exactly EXPECTED field names for LABEL."
  (unless (and (proper-list-p data) (seq-every-p #'consp data))
    (signal 'chat-execution-invalid-request (list (format "invalid %s" label))))
  (let ((actual (mapcar (lambda (entry) (format "%s" (car entry))) data))
        (wanted (mapcar (lambda (key) (format "%s" key)) expected)))
    (unless (and (= (length actual) (length (delete-dups (copy-sequence actual))))
                 (equal (sort actual #'string-lessp)
                        (sort wanted #'string-lessp)))
      (signal 'chat-execution-invalid-request
              (list (format "invalid %s fields" label)))))
  data)

(defun chat-execution--request-to-json (request)
  "Return durable JSON-friendly data for REQUEST."
  `((id . ,(chat-execution-request-id request))
    (backend . ,(symbol-name (chat-execution-request-backend request)))
    (command . ,(chat-execution-request-command request))
    (directory . ,(chat-execution-request-directory request))
    (suppliedEnvironmentKeys . ,(chat-execution--environment-keys
                                  (chat-execution-request-environment request)))
    (sessionId . ,(chat-execution-request-session-id request))
    (turnId . ,(chat-execution-request-turn-id request))
    (taskId . ,(chat-execution-request-task-id request))
    (parentId . ,(chat-execution-request-parent-id request))
    (idempotency . ,(symbol-name
                     (chat-execution-request-idempotency request)))
    (timeout . ,(chat-execution-request-timeout request))
    (policy . ,(symbol-name (chat-execution-request-policy request)))
    (readRoots . ,(chat-execution-request-read-roots request))
    (writeRoots . ,(chat-execution-request-write-roots request))
    (network . ,(and (chat-execution-request-network request) t))
    (environmentKeys . ,(chat-execution-request-environment-keys request))
    (requireProcessTreeCleanup .
                               ,(and (chat-execution-request-require-process-tree-cleanup
                                      request)
                                     t))
    (metadata . ,(chat-execution-request-metadata request))))

(defun chat-execution--request-from-json (data)
  "Return an execution request decoded from DATA."
  (chat-execution--assert-json-keys
   data chat-execution--request-json-keys "execution request")
  (unless (and (stringp (alist-get 'id data))
               (not (string-empty-p (alist-get 'id data))))
    (signal 'chat-execution-invalid-request (list "request id")))
  (chat-execution--validate-request
   (chat-execution-request-create
    :id (alist-get 'id data)
    :backend (chat-execution--symbol
              (alist-get 'backend data) "backend")
    :command (append (alist-get 'command data) nil)
    :directory (alist-get 'directory data)
    ;; Values are deliberately not durable.  A retry uses the caller's
    ;; current environment unless it supplies fresh overrides.
    :environment nil
    :session-id (alist-get 'sessionId data)
    :turn-id (alist-get 'turnId data)
    :task-id (alist-get 'taskId data)
    :parent-id (alist-get 'parentId data)
    :idempotency (chat-execution--symbol
                  (alist-get 'idempotency data) "idempotency"
                  chat-execution-idempotency-classes)
    :timeout (alist-get 'timeout data)
    :metadata (alist-get 'metadata data)
    :policy (chat-execution--symbol
             (alist-get 'policy data) "policy" chat-execution-policy-ids)
    :read-roots (append (alist-get 'readRoots data) nil)
    :write-roots (append (alist-get 'writeRoots data) nil)
    :network (eq (alist-get 'network data) t)
    :environment-keys
    (append (alist-get 'environmentKeys data) nil)
    :require-process-tree-cleanup
    (eq (alist-get 'requireProcessTreeCleanup data) t))))

(defun chat-execution--attempt-to-json (attempt)
  "Return durable JSON-friendly data for ATTEMPT."
  `((number . ,(plist-get attempt :number))
    (status . ,(symbol-name (plist-get attempt :status)))
    (startedAt . ,(plist-get attempt :started-at))
    (endedAt . ,(plist-get attempt :ended-at))
    (exitCode . ,(plist-get attempt :exit-code))
    (reason . ,(plist-get attempt :reason))))

(defun chat-execution--attempt-from-json (data)
  "Return an attempt plist decoded from DATA."
  (chat-execution--assert-json-keys
   data chat-execution--attempt-json-keys "execution attempt")
  (unless (and (integerp (alist-get 'number data))
               (> (alist-get 'number data) 0))
    (signal 'chat-execution-invalid-request (list "attempt number")))
  (list :number (alist-get 'number data)
        :status (chat-execution--symbol
                 (alist-get 'status data) "attempt status"
                 chat-execution-attempt-statuses)
        :started-at (alist-get 'startedAt data)
        :ended-at (alist-get 'endedAt data)
        :exit-code (alist-get 'exitCode data)
        :reason (alist-get 'reason data)))

(defun chat-execution--record-to-json (record)
  "Return durable JSON-friendly data for RECORD."
  `((id . ,(chat-execution-record-id record))
    (status . ,(symbol-name (chat-execution-record-status record)))
    (createdAt . ,(chat-execution-record-created-at record))
    (updatedAt . ,(chat-execution-record-updated-at record))
    (request . ,(chat-execution--request-to-json
                  (chat-execution-record-request record)))
    (attempts . ,(mapcar #'chat-execution--attempt-to-json
                         (chat-execution-record-attempts record)))))

(defun chat-execution--record-from-json (data)
  "Return an execution record decoded from DATA."
  (chat-execution--assert-json-keys
   data chat-execution--record-json-keys "execution record")
  (let* ((id (alist-get 'id data))
         (request (chat-execution--request-from-json
                   (alist-get 'request data))))
    (unless (and (stringp id) (not (string-empty-p id))
                 (equal id (chat-execution-request-id request)))
      (signal 'chat-execution-invalid-request
              (list "record and request ids" id
                    (chat-execution-request-id request))))
    (chat-execution-record-create
     :id id
     :request request
     :status (chat-execution--symbol
              (alist-get 'status data) "record status"
              chat-execution-record-statuses)
     :attempts (mapcar #'chat-execution--attempt-from-json
                       (alist-get 'attempts data))
     :created-at (alist-get 'createdAt data)
     :updated-at (alist-get 'updatedAt data))))

(defun chat-execution--state-file ()
  "Return the durable execution state file."
  (expand-file-name "records.json" chat-execution-directory))

(defun chat-execution-save ()
  "Atomically persist all execution records."
  (make-directory chat-execution-directory t)
  (let* ((target (chat-execution--state-file))
         (temp (make-temp-file
                (expand-file-name ".executions-" chat-execution-directory)))
         records)
    (unwind-protect
        (progn
          (maphash (lambda (_id record) (push record records))
                   chat-execution--records)
          (setq records
                (sort records
                      (lambda (left right)
                        (string< (chat-execution-record-id left)
                                 (chat-execution-record-id right)))))
          (with-temp-file temp
            (insert
             (json-encode
              `((records . ,(mapcar #'chat-execution--record-to-json
                                    records))))))
          (rename-file temp target t))
      (when (file-exists-p temp)
        (delete-file temp))))
  t)

(defun chat-execution--maybe-save ()
  "Persist execution records when automatic saving is enabled."
  (when chat-execution-auto-save
    (chat-execution-save)))

(defun chat-execution--event (record type &optional attempt reason)
  "Publish TYPE for RECORD, ATTEMPT and optional REASON."
  (let* ((request (chat-execution-record-request record))
         (command (chat-execution-request-command request)))
    (chat-event-emit
     type
     :session-id (chat-execution-request-session-id request)
     :turn-id (chat-execution-request-turn-id request)
     :task-id (chat-execution-request-task-id request)
     :parent-id (chat-execution-request-parent-id request)
     :source 'execution
     :payload
     (delq nil
           (list (cons 'execution_id (chat-execution-record-id record))
                 (cons 'backend
                       (symbol-name (chat-execution-request-backend request)))
                 (cons 'policy
                       (symbol-name (chat-execution-request-policy request)))
                 (cons 'network
                       (and (chat-execution-request-network request) t))
                 (cons 'attempt (and attempt (plist-get attempt :number)))
                 (cons 'status
                       (symbol-name (chat-execution-record-status record)))
                 (cons 'program (car command))
                 (cons 'argument_count (max 0 (1- (length command))))
                 (cons 'idempotency
                       (symbol-name
                        (chat-execution-request-idempotency request)))
                 (when-let* ((evidence-id
                              (alist-get
                               'permissionEvidenceId
                               (chat-execution-request-metadata request))))
                   (cons 'permission_evidence_id evidence-id))
                 (and reason
                      (cons 'reason
                            (truncate-string-to-width
                             (format "%s" reason) 512 nil nil t))))))))

(defun chat-execution--last-attempt (record)
  "Return RECORD's latest attempt plist."
  (car (last (chat-execution-record-attempts record))))

(defun chat-execution--set-last-attempt (record attempt)
  "Replace RECORD's latest attempt with ATTEMPT."
  (let ((attempts (chat-execution-record-attempts record)))
    (setf (chat-execution-record-attempts record)
          (append (butlast attempts) (list attempt)))))

(defun chat-execution--finish (record status &optional exit-code reason)
  "Finish RECORD once with STATUS, EXIT-CODE and REASON."
  (when (eq (chat-execution-record-status record) 'running)
    (let ((attempt (copy-sequence (chat-execution--last-attempt record)))
          (now (chat-execution--timestamp-ms)))
      (setq attempt (plist-put attempt :status status))
      (setq attempt (plist-put attempt :ended-at now))
      (setq attempt (plist-put attempt :exit-code exit-code))
      (setq attempt (plist-put attempt :reason reason))
      (chat-execution--set-last-attempt record attempt)
      (setf (chat-execution-record-status record) status
            (chat-execution-record-updated-at record) now
            (chat-execution-record-native-handle record) nil)
      (chat-execution--maybe-save)
      (chat-execution--event record 'execution-ended attempt reason)))
  record)

(defun chat-execution--local-start (request options sentinel)
  "Start local REQUEST with process OPTIONS and wrapped SENTINEL."
  (let ((default-directory
         (file-name-as-directory
          (or (chat-execution-request-directory request)
              default-directory)))
        (process-environment
         (or (chat-execution-request-environment request)
             process-environment)))
    (make-process
     :name (or (plist-get options :name)
               (chat-execution-request-id request))
     :buffer (plist-get options :buffer)
     :command (chat-execution-request-command request)
     :stderr (plist-get options :stderr)
     :noquery (if (plist-member options :noquery)
                  (plist-get options :noquery)
                t)
     :connection-type (or (plist-get options :connection-type) 'pipe)
     :coding (plist-get options :coding)
     :filter (plist-get options :filter)
     :sentinel sentinel)))

(defun chat-execution--local-cancel (native)
  "Cancel local NATIVE process."
  (when (and (processp native) (process-live-p native))
    (delete-process native)))

(defun chat-execution--local-live-p (native)
  "Return non-nil when local NATIVE process is alive."
  (and (processp native) (process-live-p native)))

(defun chat-execution-install-local-backend ()
  "Install the explicit unrestricted local process backend."
  (chat-execution-register-backend
   (chat-execution-backend-create
    :id 'local
    :capabilities
    (chat-execution-capabilities-create
     :filesystem 'unrestricted :network 'unrestricted
     :environment 'inherited :timeout nil :process-tree-cleanup nil
     :platform system-type :availability "explicit-local")
    :start-function #'chat-execution--local-start
    :cancel-function #'chat-execution--local-cancel
    :live-p-function #'chat-execution--local-live-p)))

(defun chat-execution--start-record (record options)
  "Start a new attempt for RECORD with transient process OPTIONS."
  (let* ((request (chat-execution-record-request record))
         (backend (chat-execution-get-backend
                   (chat-execution-request-backend request)))
         (attempt-number (1+ (length (chat-execution-record-attempts record))))
         (attempt (list :number attempt-number
                        :status 'running
                        :started-at (chat-execution--timestamp-ms)))
         (user-sentinel (plist-get options :sentinel))
         native)
    (setf (chat-execution-record-status record) 'running
          (chat-execution-record-updated-at record)
          (chat-execution--timestamp-ms)
          (chat-execution-record-attempts record)
          (append (chat-execution-record-attempts record) (list attempt)))
    (puthash (chat-execution-record-id record) record chat-execution--records)
    (chat-execution--maybe-save)
    (condition-case err
        (progn
          (setq native
                (funcall
                 (chat-execution-backend-start-function backend)
                 request options
                 (lambda (process event)
                   (unless (process-live-p process)
                     (let ((forced-status
                            (process-get process
                                         'chat-execution-terminal-status))
                           (forced-reason
                            (process-get process
                                         'chat-execution-terminal-reason)))
                       (chat-execution--finish
                        record
                        (or forced-status
                            (if (zerop (process-exit-status process))
                                'completed
                              'failed))
                        (process-exit-status process)
                        (or forced-reason
                            (unless (zerop (process-exit-status process))
                              event)))))
                   (when user-sentinel
                     (funcall user-sentinel process event)))))
          (setf (chat-execution-record-native-handle record) native)
          (when (processp native)
            (process-put native 'chat-execution-record record))
          (chat-execution--event record 'execution-started attempt)
          record)
      (error
       (chat-execution--finish record 'failed nil (error-message-string err))
       (signal (car err) (cdr err))))))

(cl-defun chat-execution-start (request &rest options)
  "Start REQUEST through its backend with transient process OPTIONS.

Supported OPTIONS mirror the local process needs: :name, :buffer, :stderr,
:filter, :sentinel, :connection-type, :coding and :noquery.  They are not
persisted.  Return a backend-neutral `chat-execution-record'."
  (condition-case err
      (progn
        (chat-execution--validate-request request)
        (chat-execution-prepare-request request))
    (error
     (chat-execution--discard-network-authorization request)
     (signal (car err) (cdr err))))
  (let* ((id (chat-execution-request-id request))
         (existing (gethash id chat-execution--records)))
    (when existing
      (error "Execution request already exists: %s" id))
    (let ((now (chat-execution--timestamp-ms))
          (record (chat-execution-record-create
                   :id id :request request :status 'queued)))
      (setf (chat-execution-record-created-at record) now
            (chat-execution-record-updated-at record) now)
      (chat-execution--start-record record options))))

(defun chat-execution-get (id)
  "Return execution record ID, or nil."
  (gethash id chat-execution--records))

(defun chat-execution-list ()
  "Return execution records ordered by creation time."
  (let (records)
    (maphash (lambda (_id record) (push record records))
             chat-execution--records)
    (sort records
          (lambda (left right)
            (< (or (chat-execution-record-created-at left) 0)
               (or (chat-execution-record-created-at right) 0))))))

(defun chat-execution-native-handle (record-or-id)
  "Return live native handle for RECORD-OR-ID, or nil."
  (let ((record (if (chat-execution-record-p record-or-id)
                    record-or-id
                  (chat-execution-get record-or-id))))
    (and record (chat-execution-record-native-handle record))))

(defun chat-execution-record-for-native (native)
  "Return the execution record attached to local NATIVE process."
  (and (processp native) (process-get native 'chat-execution-record)))

(defun chat-execution-live-p (record-or-id)
  "Return non-nil when RECORD-OR-ID has a live backend handle."
  (let* ((record (if (chat-execution-record-p record-or-id)
                     record-or-id
                   (chat-execution-get record-or-id)))
         (request (and record (chat-execution-record-request record)))
         (native (and record (chat-execution-record-native-handle record))))
    (and record
         (eq (chat-execution-record-status record) 'running)
         native
         (funcall
          (chat-execution-backend-live-p-function
           (chat-execution-get-backend
            (chat-execution-request-backend request)))
          native))))

(defun chat-execution-cancel (record-or-id &optional reason)
  "Cancel RECORD-OR-ID and durably record optional REASON."
  (let* ((record (if (chat-execution-record-p record-or-id)
                     record-or-id
                   (chat-execution-get record-or-id)))
         (request (and record (chat-execution-record-request record))))
    (unless record
      (error "Unknown execution record: %s" record-or-id))
    (let ((native (chat-execution-record-native-handle record))
          (backend (chat-execution-get-backend
                    (chat-execution-request-backend request))))
      ;; Close the durable attempt before deleting the process.  A local
      ;; sentinel may run synchronously during `delete-process'; seeing the
      ;; terminal record keeps it from racing cancellation into `failed'.
      (chat-execution--finish record 'canceled nil (or reason "cancelled"))
      (when (and native
                 (funcall (chat-execution-backend-live-p-function backend)
                          native))
        (funcall (chat-execution-backend-cancel-function backend) native)))
    record))

(cl-defun chat-execution-retry
    (record-or-id &key renewed-permission environment options)
  "Explicitly retry RECORD-OR-ID.

RENEWED-PERMISSION must be non-nil for a non-idempotent request.  ENVIRONMENT
supplies fresh process values because secret values are not persisted.  OPTIONS
contains the transient start options accepted by `chat-execution-start'."
  (let* ((record (if (chat-execution-record-p record-or-id)
                     record-or-id
                   (chat-execution-get record-or-id)))
         (request (and record (chat-execution-record-request record))))
    (unless record
      (error "Unknown execution record: %s" record-or-id))
    (when (chat-execution-live-p record)
      (error "Execution is already running: %s"
             (chat-execution-record-id record)))
    (when (and (eq (chat-execution-request-idempotency request)
                   'non-idempotent)
               (not renewed-permission))
      (chat-execution--event record 'execution-retry-refused nil
                             "renewed permission required")
      (signal 'chat-execution-renewal-required
              (list (chat-execution-record-id record))))
    (setf (chat-execution-request-environment request) environment)
    (chat-execution-prepare-request request)
    (chat-execution--start-record record options)))

(defun chat-execution-load ()
  "Load execution records and interrupt stale attempts without restarting."
  (let ((file (chat-execution--state-file))
        interrupted
        parsed
        (seen (make-hash-table :test 'equal)))
    (when (file-exists-p file)
      (let* ((json-array-type 'list)
             (data (with-temp-buffer
                     (insert-file-contents file)
                     (json-read-from-string (buffer-string)))))
        (chat-execution--assert-json-keys
         data chat-execution--state-json-keys "execution state")
        (dolist (entry (alist-get 'records data))
          (let ((record (chat-execution--record-from-json entry)))
            (when (gethash (chat-execution-record-id record) seen)
              (signal 'chat-execution-invalid-request
                      (list "duplicate execution record"
                            (chat-execution-record-id record))))
            (puthash (chat-execution-record-id record) t seen)
            (when (eq (chat-execution-record-status record) 'running)
              (let ((attempt (copy-sequence
                              (chat-execution--last-attempt record)))
                    (now (chat-execution--timestamp-ms)))
                (setq attempt (plist-put attempt :status 'interrupted))
                (setq attempt (plist-put attempt :ended-at now))
                (setq attempt (plist-put attempt :reason "runtime restarted"))
                (chat-execution--set-last-attempt record attempt)
                (setf (chat-execution-record-status record) 'interrupted
                      (chat-execution-record-updated-at record) now)
                (push (cons record attempt) interrupted)))
            (push record parsed)))))
    (clrhash chat-execution--records)
    (dolist (record parsed)
      (puthash (chat-execution-record-id record)
               record chat-execution--records))
    (when interrupted
      (chat-execution-save)
      (dolist (entry interrupted)
        (chat-execution--event (car entry) 'execution-interrupted
                               (cdr entry) "runtime restarted"))))
  (hash-table-count chat-execution--records))

(defun chat-execution-initialize ()
  "Install measured backends and reconcile durable execution state."
  (chat-execution-install-local-backend)
  (when (and (eq system-type 'darwin)
             (require 'chat-execution-darwin nil t)
             (not (gethash 'darwin-sandbox chat-execution--backends)))
    (chat-execution-install-darwin-backend))
  (chat-execution-load))

(provide 'chat-execution)
;;; chat-execution.el ends here
