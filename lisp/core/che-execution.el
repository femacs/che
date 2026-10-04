;;; che-execution.el --- Execution backend contract -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Durable execution requests and attempts are separate from live Emacs
;; process objects.  Loading records marks stale running outcomes unknown, but it
;; never starts a process or repeats an external effect.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'che-authorization)
(require 'che-event)

(defgroup che-execution nil
  "Execution backend requests and attempts."
  :group 'chat)

(defconst che-execution-idempotency-classes
  '(read-only idempotent non-idempotent)
  "Retry classifications understood by the execution runtime.")

(defconst che-execution-record-statuses
  '(queued running completed failed canceled timed-out interrupted unknown-after-restart)
  "Closed set of durable execution record states.")

(defconst che-execution-attempt-statuses
  '(running completed failed canceled timed-out interrupted unknown-after-restart)
  "Closed set of durable execution attempt states.")

(defcustom che-execution-directory
  (expand-file-name "executions/" (expand-file-name "~/.che/"))
  "Directory containing durable execution records."
  :type 'directory
  :group 'che-execution)

(defcustom che-execution-auto-save t
  "When non-nil, persist execution records after every transition."
  :type 'boolean
  :group 'che-execution)

(define-error 'che-execution-invalid-request "Invalid execution request")
(define-error 'che-execution-unknown-backend "Unknown execution backend")
(define-error 'che-execution-renewal-required
  "Renewed permission is required before retry")
(define-error 'che-execution-capability-unavailable
  "Execution backend cannot satisfy the requested policy")
(define-error 'che-execution-network-authorization-required
  "Networked execution requires a fresh approval")

(cl-defstruct
    (che-execution-request
     (:constructor che-execution-request-create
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
    (che-execution-record
     (:constructor che-execution-record-create
                   (&key id request (status 'queued) attempts
                         created-at updated-at native-handle)))
  "Durable execution state plus an optional live backend handle."
  id request status attempts created-at updated-at native-handle)

(cl-defstruct
    (che-execution-capabilities
     (:constructor che-execution-capabilities-create
                   (&key filesystem network environment timeout
                         process-tree-cleanup platform availability)))
  "Measured facts exposed by one execution backend."
  filesystem network environment timeout process-tree-cleanup platform
  availability)

(cl-defstruct
    (che-execution-backend
     (:constructor che-execution-backend-create
                   (&key id capabilities start-function cancel-function
                         live-p-function)))
  "One backend implementation registered with the runtime."
  id capabilities start-function cancel-function live-p-function)

(defvar che-execution--backends (make-hash-table :test 'eq)
  "Registered execution backends by symbol.")

(defvar che-execution--records (make-hash-table :test 'equal)
  "Execution records by stable request ID.")

(defvar che-execution--initialized-context nil
  "Successfully initialized registry/backend/directory identity; never durable.")

(defvar che-execution--id-sequence 0
  "Process-local suffix for execution IDs created in one millisecond.")

(defvar che-execution-current-context nil
  "Dynamically bound session, Turn, task and parent execution correlation.")

(defvar che-execution--network-authorizations (make-hash-table :test 'equal)
  "One-use network authorization records keyed by opaque ID.")

(defconst che-execution-policy-ids
  '(local inspect network-inspect build networked-build)
  "Closed set of execution policies understood by the runtime.")

(defcustom che-execution-restricted-environment-keys
  '("PATH" "HOME" "TMPDIR" "LANG" "LC_ALL" "LC_CTYPE" "TERM"
    "DEVELOPER_DIR" "SDKROOT")
  "Environment variables inherited by restricted execution by default."
  :type '(repeat string)
  :group 'che-execution)

(cl-defun che-execution-request-from-context
    (command &key id (backend 'local) directory environment
             session-id turn-id task-id parent-id
             (idempotency 'non-idempotent) timeout metadata
             (policy 'local) read-roots write-roots network
             environment-keys require-process-tree-cleanup
             network-authorization-id)
  "Create an execution request for COMMAND using the current correlation.

Explicit identity arguments take precedence over the dynamically bound
`che-execution-current-context'.  This is the common adapter entry point for
tool, task and extension processes; callers must still classify IDEMPOTENCY."
  (let ((context che-execution-current-context))
    (che-execution-request-create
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

(defun che-execution--timestamp-ms ()
  "Return the current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-execution-new-id ()
  "Return a fresh execution request ID."
  (format "execution-%d-%d"
          (che-execution--timestamp-ms)
          (cl-incf che-execution--id-sequence)))

(defun che-execution--symbol (value label &optional allowed)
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
      (signal 'che-execution-invalid-request (list label value)))
    symbol))

(defun che-execution--canonical-root (path)
  "Return existing PATH as a canonical directory root."
  (unless (and (stringp path) (file-directory-p path))
    (signal 'che-execution-invalid-request
            (list "execution root is not a directory" path)))
  (file-name-as-directory (file-truename (expand-file-name path))))

(defun che-execution--canonical-roots (roots)
  "Return canonical, duplicate-free directory ROOTS."
  (delete-dups (mapcar #'che-execution--canonical-root (or roots nil))))

(defun che-execution--path-in-roots-p (path roots)
  "Return non-nil when canonical PATH is equal to or inside ROOTS."
  (let ((canonical (file-name-as-directory
                    (file-truename (expand-file-name path)))))
    (seq-some (lambda (root)
                (or (equal canonical root)
                    (file-in-directory-p canonical root)))
              roots)))

(defun che-execution--backend-supports-policy-p (backend request)
  "Return non-nil when BACKEND can enforce REQUEST rather than approximate it."
  (let* ((policy (che-execution-request-policy request))
         (facts (che-execution-backend-capabilities backend)))
    (if (eq policy 'local)
        (and (eq (che-execution-backend-id backend) 'local)
             (or (not (che-execution-request-require-process-tree-cleanup request))
                 (che-execution-capabilities-process-tree-cleanup facts)))
      (and (che-execution-capabilities-p facts)
           (eq (che-execution-capabilities-filesystem facts) 'scoped)
           (eq (che-execution-capabilities-network facts) 'controlled)
           (eq (che-execution-capabilities-environment facts) 'explicit)
           (che-execution-capabilities-timeout facts)
           (or (not (che-execution-request-require-process-tree-cleanup request))
               (che-execution-capabilities-process-tree-cleanup facts))))))

(defun che-execution--network-effect-digest (request)
  "Freeze REQUEST's backend, policy, argv and declared network intent."
  (secure-hash
   'sha256
   (prin1-to-string
    (list (che-execution-request-backend request)
          (che-execution-request-policy request)
          (che-execution-request-command request)
          (and (che-execution-request-network request) t)))))

(defun che-execution--consume-network-authorization (request)
  "Consume and validate REQUEST's one-use network approval."
  (let* ((id (che-execution-request-network-authorization-id request))
         (record (and id (gethash id che-execution--network-authorizations)))
         (metadata (che-execution-request-metadata request)))
    (setf (che-execution-request-network-authorization-id request) nil)
    (when id
      (remhash id che-execution--network-authorizations))
    (unless (and record
                 (equal (plist-get record :effect-digest)
                        (che-execution--network-effect-digest request))
                 (equal (plist-get record :request-id)
                        (che-execution-request-id request))
                 (equal (plist-get record :session-id)
                        (che-execution-request-session-id request))
                 (equal (plist-get record :task-id)
                        (che-execution-request-task-id request))
                 (equal (plist-get record :operation)
                        (alist-get 'operation metadata))
                 (equal (plist-get record :permission-evidence-id)
                        (alist-get 'permissionEvidenceId metadata))
                 (equal (plist-get record :resource-set-digest)
                        (alist-get 'approvalResourceSetDigest metadata))
                 (equal (plist-get record :command-plan-digest)
                        (alist-get 'approvalCommandPlanDigest metadata)))
      (signal 'che-execution-network-authorization-required
              (list (che-execution-request-id request))))
    t))

(defun che-execution--discard-network-authorization (request)
  "Revoke REQUEST's unconsumed transient network authorization, if any."
  (when (che-execution-request-p request)
    (let ((id (che-execution-request-network-authorization-id request)))
      (setf (che-execution-request-network-authorization-id request) nil)
      (when id
        (remhash id che-execution--network-authorizations)))))

(defun che-execution-prepare-request (request)
  "Normalize policy fields and prove that REQUEST's backend can enforce them."
  (let* ((policy (che-execution--symbol
                  (che-execution-request-policy request)
                  "policy" che-execution-policy-ids))
         (backend (che-execution-get-backend
                   (che-execution-request-backend request)))
         (directory (or (che-execution-request-directory request)
                        default-directory))
         (read-roots (che-execution--canonical-roots
                      (or (che-execution-request-read-roots request)
                          (and (not (eq policy 'local)) (list directory)))))
         (write-roots (che-execution--canonical-roots
                       (or (che-execution-request-write-roots request)
                           (and (memq policy '(build networked-build))
                                (list directory)))))
         (network (and (che-execution-request-network request) t)))
    (unless (memq policy che-execution-policy-ids)
      (signal 'che-execution-invalid-request (list "policy" policy)))
    (when (and (memq policy '(inspect network-inspect)) write-roots)
      (signal 'che-execution-invalid-request
              (list "inspection policy cannot write" policy write-roots)))
    (unless (or (eq policy 'local)
                (eq network
                    (and (memq policy '(network-inspect networked-build)) t)))
      (signal 'che-execution-invalid-request
              (list "network does not match policy" policy network)))
    (when (not (eq policy 'local))
      (unless (che-execution--path-in-roots-p directory read-roots)
        (signal 'che-execution-invalid-request
                (list "directory is outside read roots" directory)))
      (unless (seq-every-p
               (lambda (root) (che-execution--path-in-roots-p root read-roots))
               write-roots)
        (signal 'che-execution-invalid-request
                (list "write roots must be inside read roots" write-roots))))
    (setf (che-execution-request-policy request) policy)
    (unless (che-execution--backend-supports-policy-p backend request)
      (signal 'che-execution-capability-unavailable
              (list (che-execution-backend-id backend) policy)))
    (setf (che-execution-request-directory request)
          (file-name-as-directory (file-truename (expand-file-name directory)))
          (che-execution-request-read-roots request) read-roots
          (che-execution-request-write-roots request) write-roots
          (che-execution-request-network request) network
          (che-execution-request-environment-keys request)
          (delete-dups
           (copy-sequence
            (or (che-execution-request-environment-keys request)
                che-execution-restricted-environment-keys))))
    (when (or network (che-execution-request-network-authorization-id request))
      (che-execution--consume-network-authorization request))
    request))

(defun che-execution--validate-request (request)
  "Validate and return REQUEST."
  (unless (che-execution-request-p request)
    (signal 'che-execution-invalid-request (list request)))
  (let ((backend (che-execution--symbol
                  (che-execution-request-backend request) "backend"))
        (idempotency (che-execution--symbol
                      (che-execution-request-idempotency request)
                      "idempotency" che-execution-idempotency-classes)))
    (unless (and (listp (che-execution-request-command request))
                 (che-execution-request-command request)
                 (cl-every #'stringp
                           (che-execution-request-command request)))
      (signal 'che-execution-invalid-request
              (list "command must be a nonempty argv list")))
    (unless (memq idempotency che-execution-idempotency-classes)
      (signal 'che-execution-invalid-request
              (list "idempotency" idempotency)))
    (unless (or (null (che-execution-request-directory request))
                (stringp (che-execution-request-directory request)))
      (signal 'che-execution-invalid-request
              (list "directory" (che-execution-request-directory request))))
    (unless (or (null (che-execution-request-timeout request))
                (and (numberp (che-execution-request-timeout request))
                     (> (che-execution-request-timeout request) 0)))
      (signal 'che-execution-invalid-request
              (list "timeout" (che-execution-request-timeout request))))
    (setf (che-execution-request-backend request) backend
          (che-execution-request-idempotency request) idempotency)
    (unless (che-execution-request-id request)
      (setf (che-execution-request-id request) (che-execution-new-id)))
    request))

(defun che-execution-register-backend (backend)
  "Register BACKEND and return it."
  (unless (and (che-execution-backend-p backend)
               (symbolp (che-execution-backend-id backend))
               (che-execution-capabilities-p
                (che-execution-backend-capabilities backend))
               (functionp (che-execution-backend-start-function backend)))
    (error "Invalid execution backend: %S" backend))
  (puthash (che-execution-backend-id backend)
           backend che-execution--backends)
  backend)

(defun che-execution-backend-capability-data (id)
  "Return bounded public capability facts for backend ID."
  (let ((facts (che-execution-backend-capabilities
                (che-execution-get-backend id))))
    `((backend . ,(symbol-name id))
      (filesystem . ,(symbol-name
                       (che-execution-capabilities-filesystem facts)))
      (network . ,(symbol-name
                    (che-execution-capabilities-network facts)))
      (environment . ,(symbol-name
                        (che-execution-capabilities-environment facts)))
      (timeout . ,(and (che-execution-capabilities-timeout facts) t))
      (processTreeCleanup .
                          ,(and (che-execution-capabilities-process-tree-cleanup
                                 facts)
                                t))
      (platform . ,(che-execution-capabilities-platform facts))
      (availability . ,(che-execution-capabilities-availability facts)))))

(defun che-execution-backend-capability-snapshot ()
  "Return deterministic public facts for every installed backend."
  (let (backends)
    (maphash
     (lambda (id _backend)
       (push (che-execution-backend-capability-data id) backends))
     che-execution--backends)
    (sort backends
          (lambda (left right)
            (string< (alist-get 'backend left)
                     (alist-get 'backend right))))))

(defun che-execution-claim-network-authorization (request receipt)
  "Claim exact approval RECEIPT for one networked REQUEST.

The outer tool approval is the only policy decision.  This function consumes
its transient receipt, binds the durable request to the same session, task and
typed operation, and mints one opaque request token.  `che-execution-start'
consumes that token before any process starts; retries need a new outer call."
  (che-authorization-consume-receipt receipt)
  (unless (and (memq (che-execution-request-policy request)
                     '(local network-inspect networked-build))
               (che-execution-request-network request))
    (signal 'che-execution-invalid-request
            (list "request is not a network policy")))
  (unless (che-execution-request-id request)
    (setf (che-execution-request-id request) (che-execution-new-id)))
  (let* ((metadata (che-execution-request-metadata request))
         (operation (alist-get 'operation metadata))
         (session-id (che-execution-request-session-id request))
         (task-id (che-execution-request-task-id request)))
    (unless (and (equal session-id
                        (che-authorization-receipt-session-id receipt))
                 (equal task-id
                        (che-authorization-receipt-task-id receipt))
                 (equal operation
                        (che-authorization-receipt-operation receipt)))
      (signal 'che-execution-invalid-request
              (list "network approval identity mismatch"
                    session-id task-id operation)))
    (setq metadata
          (append
           (list
            (cons 'permissionEvidenceId
                  (che-authorization-receipt-decision-evidence-id receipt))
            (cons 'approvalReceiptId
                  (che-authorization-receipt-id receipt))
            (cons 'approvalRepositoryId
                  (che-authorization-receipt-repository-id receipt))
            (cons 'approvalResourceSetDigest
                  (che-authorization-receipt-resource-set-digest receipt))
            (cons 'approvalCommandPlanDigest
                  (che-authorization-receipt-command-plan-digest receipt)))
           (cl-remove-if
            (lambda (entry)
              (memq (car entry)
                    '(permissionEvidenceId approvalReceiptId
                      approvalRepositoryId approvalResourceSetDigest
                      approvalCommandPlanDigest)))
            metadata)))
    (setf (che-execution-request-metadata request) metadata)
    (let ((id (format "network-authorization-%s-%d"
                      (che-execution-request-id request)
                      (che-execution--timestamp-ms))))
      (puthash
       id
       (list :request-id (che-execution-request-id request)
             :effect-digest (che-execution--network-effect-digest request)
             :session-id session-id
             :task-id task-id
             :operation operation
             :permission-evidence-id
             (che-authorization-receipt-decision-evidence-id receipt)
             :resource-set-digest
             (che-authorization-receipt-resource-set-digest receipt)
             :command-plan-digest
             (che-authorization-receipt-command-plan-digest receipt))
       che-execution--network-authorizations)
      (setf (che-execution-request-network-authorization-id request) id)))
  request)

(defun che-execution-get-backend (id)
  "Return registered backend ID or signal explicitly."
  (or (gethash id che-execution--backends)
      (signal 'che-execution-unknown-backend (list id))))

(defun che-execution-backend-for-policy (policy)
  "Return an installed backend that enforces POLICY without fallback."
  (if (eq policy 'local)
      'local
    (let ((backend (gethash 'darwin-sandbox che-execution--backends)))
      (if (and backend
               (equal (che-execution-capabilities-availability
                       (che-execution-backend-capabilities backend))
                      "available"))
          'darwin-sandbox
        (signal 'che-execution-capability-unavailable (list policy))))))

(defun che-execution--environment-keys (environment)
  "Return variable names from process ENVIRONMENT without their values."
  (delete-dups
   (delq nil
         (mapcar (lambda (entry)
                   (and (stringp entry)
                        (car (split-string entry "=" t))))
                 environment))))

(defconst che-execution--request-json-keys
  '(id backend command directory suppliedEnvironmentKeys sessionId turnId taskId
    parentId idempotency timeout policy readRoots writeRoots network
    environmentKeys requireProcessTreeCleanup metadata)
  "Exact fields in one durable execution request.")

(defconst che-execution--attempt-json-keys
  '(number status startedAt endedAt exitCode reason)
  "Exact fields in one durable execution attempt.")

(defconst che-execution--record-json-keys
  '(id status createdAt updatedAt request attempts)
  "Exact fields in one durable execution record.")

(defconst che-execution--state-json-keys '(records)
  "Exact fields in the durable execution state root.")

(defun che-execution--assert-json-keys (data expected label)
  "Require DATA to contain exactly EXPECTED field names for LABEL."
  (unless (and (proper-list-p data) (seq-every-p #'consp data))
    (signal 'che-execution-invalid-request (list (format "invalid %s" label))))
  (let ((actual (mapcar (lambda (entry) (format "%s" (car entry))) data))
        (wanted (mapcar (lambda (key) (format "%s" key)) expected)))
    (unless (and (= (length actual) (length (delete-dups (copy-sequence actual))))
                 (equal (sort actual #'string-lessp)
                        (sort wanted #'string-lessp)))
      (signal 'che-execution-invalid-request
              (list (format "invalid %s fields" label)))))
  data)

(defun che-execution--request-to-json (request)
  "Return durable JSON-friendly data for REQUEST."
  `((id . ,(che-execution-request-id request))
    (backend . ,(symbol-name (che-execution-request-backend request)))
    (command . ,(che-execution-request-command request))
    (directory . ,(che-execution-request-directory request))
    (suppliedEnvironmentKeys . ,(che-execution--environment-keys
                                  (che-execution-request-environment request)))
    (sessionId . ,(che-execution-request-session-id request))
    (turnId . ,(che-execution-request-turn-id request))
    (taskId . ,(che-execution-request-task-id request))
    (parentId . ,(che-execution-request-parent-id request))
    (idempotency . ,(symbol-name
                     (che-execution-request-idempotency request)))
    (timeout . ,(che-execution-request-timeout request))
    (policy . ,(symbol-name (che-execution-request-policy request)))
    (readRoots . ,(che-execution-request-read-roots request))
    (writeRoots . ,(che-execution-request-write-roots request))
    (network . ,(and (che-execution-request-network request) t))
    (environmentKeys . ,(che-execution-request-environment-keys request))
    (requireProcessTreeCleanup .
                               ,(and (che-execution-request-require-process-tree-cleanup
                                      request)
                                     t))
    (metadata . ,(che-execution-request-metadata request))))

(defun che-execution--request-from-json (data)
  "Return an execution request decoded from DATA."
  (che-execution--assert-json-keys
   data che-execution--request-json-keys "execution request")
  (unless (and (stringp (alist-get 'id data))
               (not (string-empty-p (alist-get 'id data))))
    (signal 'che-execution-invalid-request (list "request id")))
  (che-execution--validate-request
   (che-execution-request-create
    :id (alist-get 'id data)
    :backend (che-execution--symbol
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
    :idempotency (che-execution--symbol
                  (alist-get 'idempotency data) "idempotency"
                  che-execution-idempotency-classes)
    :timeout (alist-get 'timeout data)
    :metadata (alist-get 'metadata data)
    :policy (che-execution--symbol
             (alist-get 'policy data) "policy" che-execution-policy-ids)
    :read-roots (append (alist-get 'readRoots data) nil)
    :write-roots (append (alist-get 'writeRoots data) nil)
    :network (eq (alist-get 'network data) t)
    :environment-keys
    (append (alist-get 'environmentKeys data) nil)
    :require-process-tree-cleanup
    (eq (alist-get 'requireProcessTreeCleanup data) t))))

(defun che-execution--attempt-to-json (attempt)
  "Return durable JSON-friendly data for ATTEMPT."
  `((number . ,(plist-get attempt :number))
    (status . ,(symbol-name (plist-get attempt :status)))
    (startedAt . ,(plist-get attempt :started-at))
    (endedAt . ,(plist-get attempt :ended-at))
    (exitCode . ,(plist-get attempt :exit-code))
    (reason . ,(plist-get attempt :reason))))

(defun che-execution--attempt-from-json (data)
  "Return an attempt plist decoded from DATA."
  (che-execution--assert-json-keys
   data che-execution--attempt-json-keys "execution attempt")
  (unless (and (integerp (alist-get 'number data))
               (> (alist-get 'number data) 0))
    (signal 'che-execution-invalid-request (list "attempt number")))
  (list :number (alist-get 'number data)
        :status (che-execution--symbol
                 (alist-get 'status data) "attempt status"
                 che-execution-attempt-statuses)
        :started-at (alist-get 'startedAt data)
        :ended-at (alist-get 'endedAt data)
        :exit-code (alist-get 'exitCode data)
        :reason (alist-get 'reason data)))

(defun che-execution--record-to-json (record)
  "Return durable JSON-friendly data for RECORD."
  `((id . ,(che-execution-record-id record))
    (status . ,(symbol-name (che-execution-record-status record)))
    (createdAt . ,(che-execution-record-created-at record))
    (updatedAt . ,(che-execution-record-updated-at record))
    (request . ,(che-execution--request-to-json
                  (che-execution-record-request record)))
    (attempts . ,(mapcar #'che-execution--attempt-to-json
                         (che-execution-record-attempts record)))))

(defun che-execution--record-from-json (data)
  "Return an execution record decoded from DATA."
  (che-execution--assert-json-keys
   data che-execution--record-json-keys "execution record")
  (let* ((id (alist-get 'id data))
         (request (che-execution--request-from-json
                   (alist-get 'request data))))
    (unless (and (stringp id) (not (string-empty-p id))
                 (equal id (che-execution-request-id request)))
      (signal 'che-execution-invalid-request
              (list "record and request ids" id
                    (che-execution-request-id request))))
    (che-execution-record-create
     :id id
     :request request
     :status (che-execution--symbol
              (alist-get 'status data) "record status"
              che-execution-record-statuses)
     :attempts (mapcar #'che-execution--attempt-from-json
                       (alist-get 'attempts data))
     :created-at (alist-get 'createdAt data)
     :updated-at (alist-get 'updatedAt data))))

(defun che-execution--state-file ()
  "Return the durable execution state file."
  (expand-file-name "records.json" che-execution-directory))

(defun che-execution-save ()
  "Atomically persist all execution records."
  (make-directory che-execution-directory t)
  (let* ((target (che-execution--state-file))
         (temp (make-temp-file
                (expand-file-name ".executions-" che-execution-directory)))
         records)
    (unwind-protect
        (progn
          (maphash (lambda (_id record) (push record records))
                   che-execution--records)
          (setq records
                (sort records
                      (lambda (left right)
                        (string< (che-execution-record-id left)
                                 (che-execution-record-id right)))))
          (with-temp-file temp
            (insert
             (json-encode
              `((records . ,(mapcar #'che-execution--record-to-json
                                    records))))))
          (rename-file temp target t))
      (when (file-exists-p temp)
        (delete-file temp))))
  t)

(defun che-execution--maybe-save ()
  "Persist execution records when automatic saving is enabled."
  (when che-execution-auto-save
    (che-execution-save)))

(defun che-execution--event (record type &optional attempt reason)
  "Publish TYPE for RECORD, ATTEMPT and optional REASON."
  (let* ((request (che-execution-record-request record))
         (command (che-execution-request-command request)))
    (che-event-emit
     type
     :session-id (che-execution-request-session-id request)
     :turn-id (che-execution-request-turn-id request)
     :task-id (che-execution-request-task-id request)
     :parent-id (che-execution-request-parent-id request)
     :source 'execution
     :payload
     (delq nil
           (list (cons 'execution_id (che-execution-record-id record))
                 (cons 'backend
                       (symbol-name (che-execution-request-backend request)))
                 (cons 'policy
                       (symbol-name (che-execution-request-policy request)))
                 (cons 'network
                       (and (che-execution-request-network request) t))
                 (cons 'attempt (and attempt (plist-get attempt :number)))
                 (cons 'status
                       (symbol-name (che-execution-record-status record)))
                 (cons 'program (car command))
                 (cons 'argument_count (max 0 (1- (length command))))
                 (cons 'idempotency
                       (symbol-name
                        (che-execution-request-idempotency request)))
                 (when-let* ((evidence-id
                              (alist-get
                               'permissionEvidenceId
                               (che-execution-request-metadata request))))
                   (cons 'permission_evidence_id evidence-id))
                 (and reason
                      (cons 'reason
                            (truncate-string-to-width
                             (format "%s" reason) 512 nil nil t))))))))

(defun che-execution--last-attempt (record)
  "Return RECORD's latest attempt plist."
  (car (last (che-execution-record-attempts record))))

(defun che-execution--set-last-attempt (record attempt)
  "Replace RECORD's latest attempt with ATTEMPT."
  (let ((attempts (che-execution-record-attempts record)))
    (setf (che-execution-record-attempts record)
          (append (butlast attempts) (list attempt)))))

(defun che-execution--finish (record status &optional exit-code reason)
  "Finish RECORD once with STATUS, EXIT-CODE and REASON."
  (when (eq (che-execution-record-status record) 'running)
    (let ((attempt (copy-sequence (che-execution--last-attempt record)))
          (now (che-execution--timestamp-ms)))
      (setq attempt (plist-put attempt :status status))
      (setq attempt (plist-put attempt :ended-at now))
      (setq attempt (plist-put attempt :exit-code exit-code))
      (setq attempt (plist-put attempt :reason reason))
      (che-execution--set-last-attempt record attempt)
      (setf (che-execution-record-status record) status
            (che-execution-record-updated-at record) now
            (che-execution-record-native-handle record) nil)
      (che-execution--maybe-save)
      (che-execution--event record 'execution-ended attempt reason)))
  record)

(defun che-execution--own-process-group (process)
  "Capture the private pipe PROCESS group created by this backend."
  (let ((pid (process-id process)))
    (unless (and (eq system-type 'darwin) (integerp pid) (> pid 0))
      (signal 'che-execution-capability-unavailable
              '("owned process group is unavailable")))
    (process-put process 'che-execution-owned-process-group pid)))

(defun che-execution--terminate-owned-group (process)
  "Terminate only PROCESS's captured private group without waiting."
  (when (processp process)
    (when-let* ((pid (process-get process 'che-execution-owned-process-group)))
      (process-put process 'che-execution-owned-process-group nil)
      (ignore-errors (signal-process (- pid) 'SIGKILL)))
    (when (process-live-p process) (delete-process process))))

(defun che-execution--local-clear-timer (process)
  "Clear only the deadline owned by local PROCESS."
  (when-let* ((timer (process-get process 'che-execution-timeout-timer)))
    (when (timerp timer) (cancel-timer timer))
    (process-put process 'che-execution-timeout-timer nil)))

(defun che-execution--local-start (request options sentinel)
  "Start local REQUEST with process OPTIONS and wrapped SENTINEL."
  (let ((default-directory
         (file-name-as-directory
          (or (che-execution-request-directory request)
              default-directory)))
        (process-environment
         (or (che-execution-request-environment request)
             process-environment))
        process)
    (when (and (che-execution-request-require-process-tree-cleanup request)
               (not (and (eq system-type 'darwin)
                         (eq (or (plist-get options :connection-type) 'pipe) 'pipe))))
      (signal 'che-execution-capability-unavailable
              '("host group cleanup requires a Darwin pipe subprocess")))
    (setq process
          (make-process
           :name (or (plist-get options :name)
                     (che-execution-request-id request))
           :buffer (plist-get options :buffer)
           :command (che-execution-request-command request)
           :stderr (plist-get options :stderr)
           :noquery (if (plist-member options :noquery)
                        (plist-get options :noquery)
                      t)
           :connection-type (or (plist-get options :connection-type) 'pipe)
           :coding (plist-get options :coding)
           :filter (plist-get options :filter)
           :sentinel (lambda (native event)
                       (unless (process-live-p native)
                         (if (che-execution-request-require-process-tree-cleanup request)
                             (che-execution--terminate-owned-group native)
                           (process-put native 'che-execution-owned-process-group nil))
                         (che-execution--local-clear-timer native))
                       (funcall sentinel native event))))
    (when (and (eq system-type 'darwin)
               (eq (or (plist-get options :connection-type) 'pipe) 'pipe))
      (che-execution--own-process-group process))
    (when-let* ((timeout (che-execution-request-timeout request)))
      (process-put
       process 'che-execution-timeout-timer
       (run-at-time timeout nil
                    (lambda ()
                      (when (process-live-p process)
                        (process-put process 'che-execution-terminal-status
                                     'timed-out)
                        (process-put process 'che-execution-terminal-reason
                                     "backend timeout")
                        (che-execution--local-cancel process))))))
    process))

(defun che-execution--local-cancel (native)
  "Cancel local NATIVE process and its owned deadline."
  (when (processp native)
    (che-execution--local-clear-timer native)
    (che-execution--terminate-owned-group native)))

(defun che-execution--local-live-p (native)
  "Return non-nil when local NATIVE process is alive."
  (and (processp native) (process-live-p native)))

(defun che-execution-install-local-backend ()
  "Install the explicit unrestricted local process backend."
  (che-execution-register-backend
   (che-execution-backend-create
    :id 'local
    :capabilities
    (che-execution-capabilities-create
     :filesystem 'unrestricted :network 'unrestricted
     :environment 'inherited :timeout t
     :process-tree-cleanup (eq system-type 'darwin)
     :platform system-type :availability "explicit-local")
    :start-function #'che-execution--local-start
    :cancel-function #'che-execution--local-cancel
    :live-p-function #'che-execution--local-live-p)))

(defun che-execution--start-record (record options)
  "Start a new attempt for RECORD with transient process OPTIONS."
  (let* ((request (che-execution-record-request record))
         (backend (che-execution-get-backend
                   (che-execution-request-backend request)))
         (attempt-number (1+ (length (che-execution-record-attempts record))))
         (attempt (list :number attempt-number
                        :status 'running
                        :started-at (che-execution--timestamp-ms)))
         (user-sentinel (plist-get options :sentinel))
         native)
    (setf (che-execution-record-status record) 'running
          (che-execution-record-updated-at record)
          (che-execution--timestamp-ms)
          (che-execution-record-attempts record)
          (append (che-execution-record-attempts record) (list attempt)))
    (puthash (che-execution-record-id record) record che-execution--records)
    (che-execution--maybe-save)
    (condition-case err
        (progn
          (setq native
                (funcall
                 (che-execution-backend-start-function backend)
                 request options
                 (lambda (process event)
                   (unless (process-live-p process)
                     (let ((forced-status
                            (process-get process
                                         'che-execution-terminal-status))
                           (forced-reason
                            (process-get process
                                         'che-execution-terminal-reason)))
                       (che-execution--finish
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
          (setf (che-execution-record-native-handle record) native)
          (when (processp native)
            (process-put native 'che-execution-record record))
          (che-execution--event record 'execution-started attempt)
          (when-let* ((on-start (plist-get options :on-start)))
            (condition-case nil
                (funcall on-start record native)
              (error (message "Execution start notification callback failed"))))
          record)
      (error
       (che-execution--finish record 'failed nil (error-message-string err))
       (signal (car err) (cdr err))))))

(cl-defun che-execution-start (request &rest options)
  "Start REQUEST through its backend with transient process OPTIONS.

Supported OPTIONS mirror the local process needs: :name, :buffer, :stderr,
:filter, :sentinel, :connection-type, :coding and :noquery.  :on-start receives
RECORD and native handle after backend creation and started publication; its
errors cannot change backend outcome.  Options are not persisted.  Return a
backend-neutral `che-execution-record'."
  (condition-case err
      (progn
        (che-execution--validate-request request)
        (che-execution-prepare-request request))
    (error
     (che-execution--discard-network-authorization request)
     (signal (car err) (cdr err))))
  (let* ((id (che-execution-request-id request))
         (existing (gethash id che-execution--records)))
    (when existing
      (error "Execution request already exists: %s" id))
    (let ((now (che-execution--timestamp-ms))
          (record (che-execution-record-create
                   :id id :request request :status 'queued)))
      (setf (che-execution-record-created-at record) now
            (che-execution-record-updated-at record) now)
      (che-execution--start-record record options))))

(defun che-execution-get (id)
  "Return execution record ID, or nil."
  (gethash id che-execution--records))

(defun che-execution-list ()
  "Return execution records ordered by creation time."
  (let (records)
    (maphash (lambda (_id record) (push record records))
             che-execution--records)
    (sort records
          (lambda (left right)
            (< (or (che-execution-record-created-at left) 0)
               (or (che-execution-record-created-at right) 0))))))

(defun che-execution-native-handle (record-or-id)
  "Return live native handle for RECORD-OR-ID, or nil."
  (let ((record (if (che-execution-record-p record-or-id)
                    record-or-id
                  (che-execution-get record-or-id))))
    (and record (che-execution-record-native-handle record))))

(defun che-execution-record-for-native (native)
  "Return the execution record attached to local NATIVE process."
  (and (processp native) (process-get native 'che-execution-record)))

(defun che-execution-live-p (record-or-id)
  "Return non-nil when RECORD-OR-ID has a live backend handle."
  (let* ((record (if (che-execution-record-p record-or-id)
                     record-or-id
                   (che-execution-get record-or-id)))
         (request (and record (che-execution-record-request record)))
         (native (and record (che-execution-record-native-handle record))))
    (and record
         (eq (che-execution-record-status record) 'running)
         native
         (funcall
          (che-execution-backend-live-p-function
           (che-execution-get-backend
            (che-execution-request-backend request)))
          native))))

(defun che-execution-cancel (record-or-id &optional reason)
  "Cancel RECORD-OR-ID and durably record optional REASON."
  (let* ((record (if (che-execution-record-p record-or-id)
                     record-or-id
                   (che-execution-get record-or-id)))
         (request (and record (che-execution-record-request record))))
    (unless record
      (error "Unknown execution record: %s" record-or-id))
    (let ((native (che-execution-record-native-handle record))
          (backend (che-execution-get-backend
                    (che-execution-request-backend request))))
      ;; Close the durable attempt before deleting the process.  A local
      ;; sentinel may run synchronously during `delete-process'; seeing the
      ;; terminal record keeps it from racing cancellation into `failed'.
      (che-execution--finish record 'canceled nil (or reason "cancelled"))
      (when (and native
                 (funcall (che-execution-backend-live-p-function backend)
                          native))
        (funcall (che-execution-backend-cancel-function backend) native)))
    record))

(cl-defun che-execution-retry
    (record-or-id &key renewed-permission environment options)
  "Explicitly retry RECORD-OR-ID.

RENEWED-PERMISSION must be non-nil for a non-idempotent request.  ENVIRONMENT
supplies fresh process values because secret values are not persisted.  OPTIONS
contains the transient start options accepted by `che-execution-start'."
  (let* ((record (if (che-execution-record-p record-or-id)
                     record-or-id
                   (che-execution-get record-or-id)))
         (request (and record (che-execution-record-request record))))
    (unless record
      (error "Unknown execution record: %s" record-or-id))
    (when (che-execution-live-p record)
      (error "Execution is already running: %s"
             (che-execution-record-id record)))
    (when (and (eq (che-execution-request-idempotency request)
                   'non-idempotent)
               (not renewed-permission))
      (che-execution--event record 'execution-retry-refused nil
                             "renewed permission required")
      (signal 'che-execution-renewal-required
              (list (che-execution-record-id record))))
    (setf (che-execution-request-environment request) environment)
    (che-execution-prepare-request request)
    (che-execution--start-record record options)))

(defun che-execution-load ()
  "Load records, marking stale running outcomes unknown without restarting."
  (let ((file (che-execution--state-file))
        interrupted
        parsed
        (seen (make-hash-table :test 'equal)))
    (when (file-exists-p file)
      (let* ((json-array-type 'list)
             (data (with-temp-buffer
                     (insert-file-contents file)
                     (json-read-from-string (buffer-string)))))
        (che-execution--assert-json-keys
         data che-execution--state-json-keys "execution state")
        (dolist (entry (alist-get 'records data))
          (let ((record (che-execution--record-from-json entry)))
            (when (gethash (che-execution-record-id record) seen)
              (signal 'che-execution-invalid-request
                      (list "duplicate execution record"
                            (che-execution-record-id record))))
            (puthash (che-execution-record-id record) t seen)
            (when (eq (che-execution-record-status record) 'running)
              (let ((attempt (copy-sequence
                              (che-execution--last-attempt record)))
                    (now (che-execution--timestamp-ms)))
                (unless (and (eq (plist-get attempt :status) 'running)
                             (null (plist-get attempt :ended-at))
                             (null (plist-get attempt :exit-code)))
                  (signal 'che-execution-invalid-request
                          '("running execution requires a running latest attempt without terminal evidence")))
                (setq attempt (plist-put attempt :status 'unknown-after-restart))
                (setq attempt (plist-put attempt :reason "runtime restarted"))
                (che-execution--set-last-attempt record attempt)
                (setf (che-execution-record-status record) 'unknown-after-restart
                      (che-execution-record-updated-at record) now)
                (push (cons record attempt) interrupted)))
            (push record parsed)))))
    (clrhash che-execution--records)
    (dolist (record parsed)
      (puthash (che-execution-record-id record)
               record che-execution--records))
    (when interrupted
      (che-execution-save)
      (dolist (entry interrupted)
        (che-execution--event (car entry) 'execution-interrupted
                               (cdr entry) "runtime restarted"))))
  (hash-table-count che-execution--records))

(defun che-execution-initialize ()
  "Initialize an empty runtime scope once without replacing existing records."
  (let* ((directory (file-name-as-directory (expand-file-name che-execution-directory)))
         (context (list che-execution--records che-execution--backends directory)))
    (if (and (eq (nth 0 che-execution--initialized-context) che-execution--records)
             (eq (nth 1 che-execution--initialized-context) che-execution--backends)
             (equal (nth 2 che-execution--initialized-context) directory))
        (hash-table-count che-execution--records)
      (unless (zerop (hash-table-count che-execution--records))
        (signal 'che-execution-invalid-request
                '("Initialization cannot replace a nonempty execution registry")))
      (unless (gethash 'local che-execution--backends)
        (che-execution-install-local-backend))
      (when (and (eq system-type 'darwin)
                 (require 'che-execution-darwin nil t)
                 (not (gethash 'darwin-sandbox che-execution--backends)))
        (che-execution-install-darwin-backend))
      (prog1 (che-execution-load)
        (setq che-execution--initialized-context context)))))

(provide 'che-execution)
;;; che-execution.el ends here
