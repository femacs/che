;;; che-repl.el --- Persistent isolated REPL runtime -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Language adapters provide framing only.  Durable identity, bounded output,
;; task serialization, execution isolation and restart reconciliation live here.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'che-event)
(require 'che-execution)
(require 'che-session)
(require 'che-task)

(declare-function che-approval-local-execution-p "che-approval" (&optional session))

(defgroup che-repl nil
  "Persistent REPL processes owned by chat sessions."
  :group 'chat)

(defconst che-repl-statuses
  '(starting idle busy interrupted failed closed)
  "Valid REPL lifecycle states.")

(defconst che-repl-transaction-statuses
  '(queued running completed failed interrupted)
  "Valid durable REPL transaction states.")

(defconst che-repl-store-fields '(sessions)
  "Exact fields in the durable REPL store.")

(defconst che-repl-session-fields
  '(id chatSessionId adapterId directory generation status executionId
       createdAt updatedAt transactions)
  "Exact fields in one durable REPL session.")

(defconst che-repl-transaction-fields
  '(id taskId code codeTruncated output outputTruncated status exitStatus
       createdAt startedAt endedAt)
  "Exact fields in one durable REPL transaction.")

(defcustom che-repl-directory
  (expand-file-name "repl/" (expand-file-name "~/.che/"))
  "Directory containing durable REPL records."
  :type 'directory
  :group 'che-repl)

(defcustom che-repl-code-limit 16384
  "Maximum input characters retained per transaction."
  :type 'integer
  :group 'che-repl)

(defcustom che-repl-output-limit 65536
  "Maximum output characters retained per transaction."
  :type 'integer
  :group 'che-repl)

(defcustom che-repl-history-limit 50
  "Maximum transactions retained for one REPL."
  :type 'integer
  :group 'che-repl)

(defcustom che-repl-event-chunk-limit 1024
  "Maximum output characters included in one runtime event."
  :type 'integer
  :group 'che-repl)

(define-error 'che-repl-error "REPL runtime error")
(define-error 'che-repl-adapter-unavailable "REPL adapter is unavailable"
  'che-repl-error)
(define-error 'che-repl-state-error "REPL state does not permit the operation"
  'che-repl-error)

(cl-defstruct
    (che-repl-adapter (:constructor che-repl-adapter-create))
  "One language-specific process and framing adapter."
  id label availability-function command-function submit-function)

(cl-defstruct
    (che-repl-transaction (:constructor che-repl-transaction-create))
  "One bounded evaluation record plus transient completion callbacks."
  id task-id code code-truncated-p output output-truncated-p status exit-status
  created-at started-at ended-at
  ;; Live fields are never serialized.
  done-function fail-function parser-state parser-buffer diagnostic wire-code)

(cl-defstruct
    (che-repl-session (:constructor che-repl-session-create))
  "One durable REPL identity plus transient process state."
  id che-session-id adapter-id directory generation status execution-id
  created-at updated-at transactions
  ;; Live fields are never serialized.
  token active-transaction expected-stop-p)

(defvar che-repl--adapters (make-hash-table :test 'eq)
  "Registered adapters keyed by stable symbol ID.")

(defvar che-repl--sessions (make-hash-table :test 'equal)
  "Durable REPL sessions keyed by stable ID.")

(defvar che-repl--selected (make-hash-table :test 'equal)
  "Selected non-closed REPL ID keyed by owning chat session ID.")

(defvar che-repl--id-sequence 0
  "Process-local suffix used to disambiguate generated IDs.")

(defun che-repl--timestamp-ms ()
  "Return the current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-repl--new-id (prefix)
  "Return a fresh ID beginning with PREFIX."
  (format "%s-%d-%d" prefix (che-repl--timestamp-ms)
          (cl-incf che-repl--id-sequence)))

(defun che-repl--new-token ()
  "Return an unguessable process framing token."
  (secure-hash 'sha256
               (format "%s:%s:%s:%s"
                       (che-repl--timestamp-ms) (random) (emacs-pid)
                       (che-repl--new-id "token"))))

(defun che-repl-register-adapter (adapter)
  "Register ADAPTER after validating its complete contract."
  (unless (and (che-repl-adapter-p adapter)
               (symbolp (che-repl-adapter-id adapter))
               (stringp (che-repl-adapter-label adapter))
               (functionp (che-repl-adapter-availability-function adapter))
               (functionp (che-repl-adapter-command-function adapter))
               (functionp (che-repl-adapter-submit-function adapter)))
    (signal 'che-repl-error (list "invalid adapter" adapter)))
  (puthash (che-repl-adapter-id adapter) adapter che-repl--adapters)
  adapter)

(defun che-repl-adapter (id)
  "Return registered adapter ID, or signal an explicit error."
  (or (gethash id che-repl--adapters)
      (signal 'che-repl-error (list "unknown adapter" id))))

(defun che-repl-adapter-ids ()
  "Return available adapter IDs in canonical order."
  (let (ids)
    (maphash
     (lambda (id adapter)
       (when (funcall (che-repl-adapter-availability-function adapter))
         (push id ids)))
     che-repl--adapters)
    (sort ids (lambda (left right)
                (string< (symbol-name left) (symbol-name right))))))

(defun che-repl--state-file ()
  "Return the durable REPL state path."
  (expand-file-name "sessions.json" che-repl-directory))

(defun che-repl--bounded-tail (text limit)
  "Return (VALUE . TRUNCATED) for TEXT constrained to LIMIT characters."
  (let ((text (or text "")))
    (if (> (length text) limit)
        (cons (substring text (- (length text) limit)) t)
      (cons text nil))))

(defun che-repl--canonical-object (data fields label)
  "Return DATA with exact FIELDS canonicalized, or reject LABEL."
  (unless (proper-list-p data)
    (signal 'che-repl-error (list label "not an object")))
  (let (result)
    (dolist (entry data)
      (unless (consp entry)
        (signal 'che-repl-error (list label "invalid field" entry)))
      (let* ((raw-key (car entry))
             (name (cond ((symbolp raw-key) (symbol-name raw-key))
                         ((stringp raw-key) raw-key)
                         (t nil)))
             (key (and name
                       (seq-find (lambda (field)
                                   (equal name (symbol-name field)))
                                 fields))))
        (unless key
          (signal 'che-repl-error (list label "unknown field" raw-key)))
        (when (assq key result)
          (signal 'che-repl-error (list label "duplicate field" key)))
        (push (cons key (cdr entry)) result)))
    (dolist (field fields)
      (unless (assq field result)
        (signal 'che-repl-error (list label "missing field" field))))
    (nreverse result)))

(defun che-repl--closed-symbol (value allowed field)
  "Return VALUE as one member of ALLOWED, or reject FIELD."
  (let* ((name (cond ((symbolp value) (symbol-name value))
                     ((stringp value) value)
                     (t nil)))
         (result (and name
                      (seq-find (lambda (candidate)
                                  (equal name (symbol-name candidate)))
                                allowed))))
    (or result
        (signal 'che-repl-error (list "invalid" field value)))))

(defun che-repl--adapter-id-from-json (value)
  "Return registered adapter ID named by VALUE without interning input."
  (let (registered)
    (maphash (lambda (id _adapter) (push id registered)) che-repl--adapters)
    (che-repl--closed-symbol value registered "adapterId")))

(defun che-repl--json-boolean (value field)
  "Return JSON boolean VALUE as a Lisp boolean, or reject FIELD."
  (cond ((eq value t) t)
        ((eq value :json-false) nil)
        (t (signal 'che-repl-error (list "invalid" field value)))))

(defun che-repl--required-string (value field)
  "Return non-empty string VALUE, or reject FIELD."
  (unless (and (stringp value) (not (string-empty-p value)))
    (signal 'che-repl-error (list "invalid" field value)))
  value)

(defun che-repl--nullable-integer (value field)
  "Return integer or nil VALUE, or reject FIELD."
  (unless (or (null value) (integerp value))
    (signal 'che-repl-error (list "invalid" field value)))
  value)

(defun che-repl--transaction-json (transaction)
  "Return durable JSON data for TRANSACTION."
  `((id . ,(che-repl-transaction-id transaction))
    (taskId . ,(che-repl-transaction-task-id transaction))
    (code . ,(che-repl-transaction-code transaction))
    (codeTruncated . ,(if (che-repl-transaction-code-truncated-p transaction)
                          t :json-false))
    (output . ,(or (che-repl-transaction-output transaction) ""))
    (outputTruncated . ,(if (che-repl-transaction-output-truncated-p transaction)
                            t :json-false))
    (status . ,(symbol-name (che-repl-transaction-status transaction)))
    (exitStatus . ,(che-repl-transaction-exit-status transaction))
    (createdAt . ,(che-repl-transaction-created-at transaction))
    (startedAt . ,(che-repl-transaction-started-at transaction))
    (endedAt . ,(che-repl-transaction-ended-at transaction))))

(defun che-repl--transaction-from-json (data)
  "Decode one transaction from DATA without restoring live callbacks."
  (setq data (che-repl--canonical-object
              data che-repl-transaction-fields "REPL transaction"))
  (let ((code (alist-get 'code data))
        (output (alist-get 'output data)))
    (unless (stringp code)
      (signal 'che-repl-error (list "invalid" "code" code)))
    (unless (stringp output)
      (signal 'che-repl-error (list "invalid" "output" output)))
    (che-repl-transaction-create
     :id (che-repl--required-string (alist-get 'id data) "id")
     :task-id (che-repl--required-string (alist-get 'taskId data) "taskId")
     :code code
     :code-truncated-p
     (che-repl--json-boolean (alist-get 'codeTruncated data) "codeTruncated")
     :output output
     :output-truncated-p
     (che-repl--json-boolean
      (alist-get 'outputTruncated data) "outputTruncated")
     :status (che-repl--closed-symbol
              (alist-get 'status data) che-repl-transaction-statuses "status")
     :exit-status
     (che-repl--nullable-integer (alist-get 'exitStatus data) "exitStatus")
     :created-at
     (che-repl--nullable-integer (alist-get 'createdAt data) "createdAt")
     :started-at
     (che-repl--nullable-integer (alist-get 'startedAt data) "startedAt")
     :ended-at
     (che-repl--nullable-integer (alist-get 'endedAt data) "endedAt"))))

(defun che-repl--session-json (session)
  "Return durable JSON data for SESSION."
  `((id . ,(che-repl-session-id session))
    (chatSessionId . ,(che-repl-session-che-session-id session))
    (adapterId . ,(symbol-name (che-repl-session-adapter-id session)))
    (directory . ,(che-repl-session-directory session))
    (generation . ,(che-repl-session-generation session))
    (status . ,(symbol-name (che-repl-session-status session)))
    (executionId . ,(che-repl-session-execution-id session))
    (createdAt . ,(che-repl-session-created-at session))
    (updatedAt . ,(che-repl-session-updated-at session))
    (transactions . ,(vconcat
                      (mapcar #'che-repl--transaction-json
                              (che-repl-session-transactions session))))))

(defun che-repl--session-from-json (data)
  "Decode one REPL session from DATA without restoring a process."
  (setq data (che-repl--canonical-object
              data che-repl-session-fields "REPL session"))
  (let ((generation (alist-get 'generation data))
        (execution-id (alist-get 'executionId data))
        (transactions (alist-get 'transactions data))
        (transaction-ids (make-hash-table :test 'equal))
        decoded-transactions)
    (unless (and (integerp generation) (> generation 0))
      (signal 'che-repl-error (list "invalid" "generation" generation)))
    (unless (or (null execution-id) (stringp execution-id))
      (signal 'che-repl-error (list "invalid" "executionId" execution-id)))
    (unless (listp transactions)
      (signal 'che-repl-error (list "invalid" "transactions" transactions)))
    (dolist (entry transactions)
      (let* ((transaction (che-repl--transaction-from-json entry))
             (id (che-repl-transaction-id transaction)))
        (when (gethash id transaction-ids)
          (signal 'che-repl-error (list "duplicate transaction id" id)))
        (puthash id t transaction-ids)
        (push transaction decoded-transactions)))
    (che-repl-session-create
     :id (che-repl--required-string (alist-get 'id data) "id")
     :che-session-id
     (che-repl--required-string
      (alist-get 'chatSessionId data) "chatSessionId")
     :adapter-id (che-repl--adapter-id-from-json (alist-get 'adapterId data))
     :directory
     (che-repl--required-string (alist-get 'directory data) "directory")
     :generation generation
     :status (che-repl--closed-symbol
              (alist-get 'status data) che-repl-statuses "status")
     :execution-id execution-id
     :created-at
     (che-repl--nullable-integer (alist-get 'createdAt data) "createdAt")
     :updated-at
     (che-repl--nullable-integer (alist-get 'updatedAt data) "updatedAt")
     :transactions (nreverse decoded-transactions))))

(defun che-repl-save ()
  "Atomically persist bounded REPL records."
  (make-directory che-repl-directory t)
  (set-file-modes che-repl-directory #o700)
  (let ((target (che-repl--state-file))
        (temp (make-temp-file (expand-file-name ".repl-" che-repl-directory)))
        sessions)
    (unwind-protect
        (progn
          (maphash (lambda (_id session) (push session sessions))
                   che-repl--sessions)
          (setq sessions
                (sort sessions
                      (lambda (left right)
                        (string< (che-repl-session-id left)
                                 (che-repl-session-id right)))))
          (with-temp-file temp
            (insert (json-encode
                     `((sessions .
                                 ,(vconcat
                                   (mapcar #'che-repl--session-json
                                           sessions)))))))
          (set-file-modes temp #o600)
          (rename-file temp target t))
      (when (file-exists-p temp) (delete-file temp))))
  t)

(defun che-repl--emit (session type &optional transaction payload)
  "Emit session-scoped TYPE for SESSION, TRANSACTION and bounded PAYLOAD."
  (che-event-emit
   type
   :session-id (che-repl-session-che-session-id session)
   :task-id (and transaction (che-repl-transaction-task-id transaction))
   :source 'repl
   :payload
   (append
    `((repl_id . ,(che-repl-session-id session))
      (adapter . ,(symbol-name (che-repl-session-adapter-id session)))
      (generation . ,(che-repl-session-generation session))
      (status . ,(symbol-name (che-repl-session-status session))))
    (and transaction
         `((transaction_id . ,(che-repl-transaction-id transaction))))
    payload)))

(defun che-repl-load ()
  "Load REPL records, marking stale active state interrupted without replay."
  (let ((file (che-repl--state-file))
        (loaded-sessions (make-hash-table :test 'equal))
        (loaded-selected (make-hash-table :test 'equal))
        changed)
    (when (file-exists-p file)
      (let* ((json-array-type 'list)
             (data (with-temp-buffer
                     (insert-file-contents file)
                     (json-read-from-string (buffer-string)))))
        (setq data (che-repl--canonical-object
                    data che-repl-store-fields "REPL store"))
        (unless (listp (alist-get 'sessions data))
          (signal 'che-repl-error
                  (list "invalid" "sessions" (alist-get 'sessions data))))
        (dolist (entry (alist-get 'sessions data))
          (let ((session (che-repl--session-from-json entry)))
            (when (gethash (che-repl-session-id session) loaded-sessions)
              (signal 'che-repl-error
                      (list "duplicate REPL id"
                            (che-repl-session-id session))))
            (when (memq (che-repl-session-status session)
                        '(starting idle busy))
              (setf (che-repl-session-status session) 'interrupted
                    (che-repl-session-updated-at session)
                    (che-repl--timestamp-ms))
              (dolist (transaction (che-repl-session-transactions session))
                (when (memq (che-repl-transaction-status transaction)
                            '(queued running))
                  (setf (che-repl-transaction-status transaction) 'interrupted
                        (che-repl-transaction-ended-at transaction)
                        (che-repl--timestamp-ms))))
              (setq changed t))
            (puthash (che-repl-session-id session) session loaded-sessions)
            (unless (eq (che-repl-session-status session) 'closed)
              (let ((che-session-id
                     (che-repl-session-che-session-id session)))
                (when (gethash che-session-id loaded-selected)
                  (signal 'che-repl-error
                          (list "multiple active REPLs" che-session-id)))
                (puthash che-session-id (che-repl-session-id session)
                         loaded-selected)))))))
    (setq che-repl--sessions loaded-sessions
          che-repl--selected loaded-selected)
    (when changed (che-repl-save)))
  (hash-table-count che-repl--sessions))

(defun che-repl-get (id)
  "Return REPL ID, or nil."
  (gethash id che-repl--sessions))

(defun che-repl-for-che-session (che-session-or-id)
  "Return the selected REPL for CHAT-SESSION-OR-ID, or nil."
  (let* ((che-id (if (stringp che-session-or-id)
                      che-session-or-id
                    (and che-session-or-id
                         (che-session-id che-session-or-id))))
         (id (and che-id (gethash che-id che-repl--selected))))
    (and id (che-repl-get id))))

(defun che-repl-list (&optional che-session-or-id)
  "Return REPL records, optionally scoped to CHAT-SESSION-OR-ID."
  (let ((che-id (cond ((null che-session-or-id) nil)
                       ((stringp che-session-or-id) che-session-or-id)
                       (t (che-session-id che-session-or-id))))
        result)
    (maphash
     (lambda (_id session)
       (when (or (null che-id)
                 (equal che-id (che-repl-session-che-session-id session)))
         (push session result)))
     che-repl--sessions)
    (sort result (lambda (left right)
                   (< (or (che-repl-session-created-at left) 0)
                      (or (che-repl-session-created-at right) 0))))))

(defun che-repl--shell-command (_token)
  "Return the persistent shell command."
  (list "/bin/sh" "-s"))

(defun che-repl--shell-submit (session transaction code)
  "Return framed shell input for SESSION, TRANSACTION and CODE."
  (let ((token (che-repl-session-token session))
        (tx (che-repl-transaction-id transaction))
        (payload (base64-encode-string code t)))
    (format
     (concat "printf '\\036%s:B:%s\\037\\n'; "
             "eval \"$(printf %%s '%s' | /usr/bin/base64 -D)\"; "
             "__chat_repl_status=$?; "
             "printf '\\n\\036%s:E:%s:%%s\\037\\n' \"$__chat_repl_status\"\n")
     token tx payload token tx)))

(defun che-repl--clojure-program (token)
  "Return the official CLI loop program framed by TOKEN."
  (format
   (concat
    "(do (require '[clojure.string :as str]) "
    "(import '[java.util Base64]) "
    "(let [decoder (Base64/getDecoder) reader (java.io.BufferedReader. *in*)] "
    "(doseq [line (line-seq reader)] "
    "(let [[tx payload] (str/split line #\"\\t\" 2)] "
    "(println (str \"\\u001e%s:B:\" tx \"\\u001f\")) "
    "(try (let [value (load-string (String. (.decode decoder payload) \"UTF-8\"))] "
    "(prn value) (println (str \"\\u001e%s:E:\" tx \":0\\u001f\"))) "
    "(catch Throwable error (.printStackTrace error *out*) "
    "(println (str \"\\u001e%s:E:\" tx \":1\\u001f\")))) "
    "(flush)))))")
   token token token))

(defun che-repl--clojure-tools-jar (program)
  "Return PROGRAM's single bundled Clojure tools jar without resolving deps."
  (with-temp-buffer
    (let ((status (process-file program nil t nil "-Sdescribe")))
      (unless (zerop status)
        (signal 'che-repl-adapter-unavailable
                (list 'clojure "-Sdescribe failed" status)))
      (goto-char (point-min))
      (unless (re-search-forward
               ":install-dir[[:space:]]+\"\\([^\"]+\\)\"" nil t)
        (signal 'che-repl-adapter-unavailable
                (list 'clojure "install directory is missing")))
      (let* ((directory (match-string 1))
             (jars (directory-files
                    (expand-file-name "libexec" directory) t
                    "\\`clojure-tools-.*\\.jar\\'")))
        (unless (= (length jars) 1)
          (signal 'che-repl-adapter-unavailable
                  (list 'clojure "expected one bundled tools jar" jars)))
        (car jars)))))

(defun che-repl--clojure-command (token)
  "Return an official Clojure CLI command using TOKEN."
  (let ((program (executable-find "clojure")))
    (unless program
      (signal 'che-repl-adapter-unavailable (list 'clojure)))
    (let ((jar (che-repl--clojure-tools-jar program)))
      (list program "-Srepro"
            "-Sdeps"
            (format "{:deps {org.clojure/clojure {:local/root %S}}}" jar)
            "-M" "-e" (che-repl--clojure-program token)))))

(defun che-repl--clojure-submit (_session transaction code)
  "Return one line of official CLI input for TRANSACTION and CODE."
  (format "%s\t%s\n" (che-repl-transaction-id transaction)
          (base64-encode-string code t)))

(defun che-repl-install-default-adapters ()
  "Install canonical shell and official Clojure CLI adapters."
  (che-repl-register-adapter
   (che-repl-adapter-create
    :id 'shell :label "Shell"
    :availability-function (lambda () (file-executable-p "/bin/sh"))
    :command-function #'che-repl--shell-command
    :submit-function #'che-repl--shell-submit))
  (che-repl-register-adapter
   (che-repl-adapter-create
    :id 'clojure :label "Clojure"
    :availability-function (lambda () (and (executable-find "clojure") t))
    :command-function #'che-repl--clojure-command
    :submit-function #'che-repl--clojure-submit)))

(defun che-repl--active-process (session)
  "Return SESSION's live native process, or nil."
  (let ((record (and (che-repl-session-execution-id session)
                     (che-execution-get
                      (che-repl-session-execution-id session)))))
    (and record (che-execution-live-p record)
         (che-execution-native-handle record))))

(defun che-repl--append-output (session transaction chunk)
  "Append bounded CHUNK to TRANSACTION and emit an output event."
  (unless (string-empty-p chunk)
    (pcase-let ((`(,value . ,truncated)
                 (che-repl--bounded-tail
                  (concat (or (che-repl-transaction-output transaction) "")
                          chunk)
                  che-repl-output-limit)))
      (setf (che-repl-transaction-output transaction) value
            (che-repl-transaction-output-truncated-p transaction)
            (or truncated
                (che-repl-transaction-output-truncated-p transaction)))
      (che-repl--emit
       session 'repl-output transaction
       `((chunk . ,(car (che-repl--bounded-tail
                         chunk che-repl-event-chunk-limit)))
         (truncated . ,(and (che-repl-transaction-output-truncated-p
                             transaction) t)))))))

(defun che-repl--trim-history (session)
  "Bound SESSION's durable transaction history."
  (let ((transactions (che-repl-session-transactions session)))
    (when (> (length transactions) che-repl-history-limit)
      (setf (che-repl-session-transactions session)
            (last transactions che-repl-history-limit)))))

(defun che-repl--finish-transaction (session transaction exit-status)
  "Finish TRANSACTION for SESSION with EXIT-STATUS exactly once."
  (when (eq (che-repl-transaction-status transaction) 'running)
    (let ((success (zerop exit-status))
          (done (che-repl-transaction-done-function transaction))
          (fail (che-repl-transaction-fail-function transaction)))
      (setf (che-repl-transaction-status transaction)
            (if success 'completed 'failed)
            (che-repl-transaction-exit-status transaction) exit-status
            (che-repl-transaction-ended-at transaction) (che-repl--timestamp-ms)
            (che-repl-transaction-done-function transaction) nil
            (che-repl-transaction-fail-function transaction) nil
            (che-repl-session-active-transaction session) nil
            (che-repl-session-status session) 'idle
            (che-repl-session-updated-at session) (che-repl--timestamp-ms))
      (che-repl--trim-history session)
      (che-repl-save)
      (che-repl--emit session
                       (if success 'repl-eval-completed 'repl-eval-failed)
                       transaction `((exit_status . ,exit-status)))
      (if success
          (when done (funcall done (che-repl-transaction-output transaction)))
        (when fail
          (funcall fail
                   (format "REPL input failed with status %d" exit-status)))))))

(defun che-repl--parse-output (session chunk)
  "Consume framed process CHUNK for SESSION without prompt heuristics."
  (when-let ((transaction (che-repl-session-active-transaction session)))
    (let* ((token (che-repl-session-token session))
           (tx (che-repl-transaction-id transaction))
           (begin (format "\x1e%s:B:%s\x1f" token tx))
           (end-prefix (format "\x1e%s:E:%s:" token tx))
           (buffer (concat (or (che-repl-transaction-parser-buffer transaction) "")
                           chunk)))
      (when (eq (che-repl-transaction-parser-state transaction) 'waiting-begin)
        (if-let ((position (string-match (regexp-quote begin) buffer)))
            (progn
              (unless (zerop position)
                (setf (che-repl-transaction-diagnostic transaction)
                      (car (che-repl--bounded-tail
                            (concat (or (che-repl-transaction-diagnostic
                                         transaction) "")
                                    (substring buffer 0 position))
                            8192))))
              (setq buffer (substring buffer (+ position (length begin))))
              (when (string-prefix-p "\n" buffer)
                (setq buffer (substring buffer 1)))
              (setf (che-repl-transaction-parser-state transaction) 'capturing))
          (let ((flush (max 0 (- (length buffer) (length begin)))))
            (when (> flush 0)
              (setf (che-repl-transaction-diagnostic transaction)
                    (car (che-repl--bounded-tail
                          (concat (or (che-repl-transaction-diagnostic
                                       transaction) "")
                                  (substring buffer 0 flush))
                          8192)))
              (setq buffer (substring buffer flush))))))
      (if (not (eq (che-repl-transaction-parser-state transaction) 'capturing))
          (let ((keep (min (length buffer) (length begin))))
            (setf (che-repl-transaction-parser-buffer transaction)
                  (substring buffer (- (length buffer) keep))))
        (let ((regexp (concat (regexp-quote end-prefix)
                              "\\([0-9]+\\)\x1f")))
          (if-let ((position (string-match regexp buffer)))
              (let ((output (substring buffer 0 position))
                    (exit-status (string-to-number (match-string 1 buffer))))
                (when (string-suffix-p "\n" output)
                  (setq output (substring output 0 -1)))
                (che-repl--append-output session transaction output)
                (setf (che-repl-transaction-parser-buffer transaction)
                      (substring buffer (match-end 0)))
                (che-repl--finish-transaction session transaction exit-status))
            (let* ((keep (+ (length end-prefix) 24))
                   (flush (max 0 (- (length buffer) keep))))
              (when (> flush 0)
                (che-repl--append-output session transaction
                                          (substring buffer 0 flush))
                (setq buffer (substring buffer flush)))
              (setf (che-repl-transaction-parser-buffer transaction) buffer))))))))

(defun che-repl--process-ended (session process event)
  "Reconcile SESSION after PROCESS terminates with EVENT."
  (let ((record (and (che-repl-session-execution-id session)
                     (che-execution-get
                      (che-repl-session-execution-id session)))))
    (unless (or (eq (che-repl-session-status session) 'closed)
                (che-repl-session-expected-stop-p session)
                ;; `che-execution--finish' clears the native handle before
                ;; invoking this user sentinel.  The process retains its
                ;; owning record, which also distinguishes an old generation
                ;; exiting after reset from the current process.
                (not (eq (process-get process 'che-execution-record) record)))
      (when-let ((transaction (che-repl-session-active-transaction session)))
        (let* ((fail (che-repl-transaction-fail-function transaction))
               (diagnostic
                (string-trim
                 (concat (or (che-repl-transaction-diagnostic transaction) "")
                         (or (che-repl-transaction-parser-buffer transaction) ""))))
               (reason
                (concat
                 (format "REPL process ended: %s" (string-trim event))
                 (if (string-empty-p diagnostic)
                     ""
                   (format "\n%s"
                           (car (che-repl--bounded-tail diagnostic 2048)))))))
          (setf (che-repl-transaction-status transaction) 'interrupted
                (che-repl-transaction-ended-at transaction)
                (che-repl--timestamp-ms)
                (che-repl-transaction-done-function transaction) nil
                (che-repl-transaction-fail-function transaction) nil)
          (when fail (funcall fail reason))))
      (setf (che-repl-session-active-transaction session) nil
            (che-repl-session-status session)
            (if (and (processp process) (zerop (process-exit-status process)))
                'interrupted 'failed)
            (che-repl-session-updated-at session) (che-repl--timestamp-ms))
      (che-repl-save)
      (che-repl--emit session 'repl-process-ended nil
                       `((reason . ,(truncate-string-to-width
                                     (string-trim event) 256 nil nil t)))))))

(defun che-repl--execution-boundary (session)
  "Return (BACKEND . POLICY) for REPL SESSION under the current approval mode.

Explicit approval or dangerous mode uses unrestricted local execution;
purely automatic decisions keep the build sandbox."
  (let* ((che-id (che-repl-session-che-session-id session))
         (che-session
          (or (and (boundp 'che-tool-caller-current-session)
                   che-tool-caller-current-session)
              (and (boundp 'che--current-session)
                   che--current-session)
              (and che-id (ignore-errors (che-session-get che-id)))))
         (local
          (and (fboundp 'che-approval-local-execution-p)
               (che-approval-local-execution-p che-session))))
    (if local
        (cons 'local 'local)
      (cons (che-execution-backend-for-policy 'build) 'build))))

(defun che-repl--execution-error (session execution-id reason)
  "Fail current SESSION execution before publishing any consumer callback."
  (when (and (equal execution-id (che-repl-session-execution-id session))
             (not (memq (che-repl-session-status session) '(closed failed))))
    (let ((transaction (che-repl-session-active-transaction session)) fail)
      (when transaction
        (setq fail (che-repl-transaction-fail-function transaction))
        (setf (che-repl-transaction-status transaction) 'interrupted
              (che-repl-transaction-ended-at transaction) (che-repl--timestamp-ms)
              (che-repl-transaction-done-function transaction) nil
              (che-repl-transaction-fail-function transaction) nil))
      (setf (che-repl-session-active-transaction session) nil
            (che-repl-session-status session) 'failed
            (che-repl-session-updated-at session) (che-repl--timestamp-ms))
      (che-repl-save)
      (che-repl--emit session 'repl-process-ended nil
                      `((reason . ,(truncate-string-to-width reason 256 nil nil t))))
      (when fail (funcall fail reason)))))

(defun che-repl--start-process (session)
  "Start SESSION through a capability-proven execution backend."
  (let* ((adapter (che-repl-adapter (che-repl-session-adapter-id session)))
         (available
          (funcall (che-repl-adapter-availability-function adapter))))
    (unless available
      (signal 'che-repl-adapter-unavailable
              (list (che-repl-session-adapter-id session))))
    (let* ((token (che-repl--new-token))
           (command (funcall (che-repl-adapter-command-function adapter) token))
           (directory (che-repl-session-directory session))
           (execution-id (che-execution-new-id))
           (boundary (che-repl--execution-boundary session))
           (backend (car boundary))
           (policy (cdr boundary))
           (request
            (if (eq policy 'local)
                (che-execution-request-from-context
                 command
                 :id execution-id
                 :backend backend
                 :directory directory
                 :environment (copy-sequence process-environment)
                 :session-id (che-repl-session-che-session-id session)
                 :idempotency 'non-idempotent
                 :policy 'local
                 :metadata `((kind . "repl")
                             (replId . ,(che-repl-session-id session))
                             (adapter . ,(symbol-name
                                          (che-repl-session-adapter-id
                                           session)))))
              (che-execution-request-from-context
               command
               :id execution-id
               :backend backend
               :directory directory
               :environment process-environment
               :session-id (che-repl-session-che-session-id session)
               :idempotency 'non-idempotent
               :policy 'build
               :read-roots (list directory)
               :write-roots (list directory)
               :network nil
               :require-process-tree-cleanup t
               :metadata `((kind . "repl")
                           (replId . ,(che-repl-session-id session))
                           (adapter . ,(symbol-name
                                        (che-repl-session-adapter-id
                                         session))))))))
      (setf (che-repl-session-token session) token
            (che-repl-session-execution-id session) execution-id
            (che-repl-session-status session) 'starting
            (che-repl-session-updated-at session) (che-repl--timestamp-ms))
      (condition-case err
          (progn
            (che-execution-start
             request
             :name (format "che-repl-%s" (che-repl-session-id session))
             :connection-type 'pipe
             :coding 'utf-8-unix
             :noquery t
             :on-error (lambda (_record reason)
                         (che-repl--execution-error session execution-id reason))
             :on-start
             (lambda (record _process)
               (if (and (equal execution-id (che-repl-session-execution-id session))
                        (eq (che-repl-session-status session) 'starting))
                   (progn
                     (setf (che-repl-session-status session) 'idle
                           (che-repl-session-updated-at session) (che-repl--timestamp-ms))
                     (che-repl-save)
                     (che-repl--emit session 'repl-started))
                 (che-execution-cancel record "REPL admission superseded")))
             :filter (lambda (_process chunk)
                       (when (equal execution-id (che-repl-session-execution-id session))
                         (che-repl--parse-output session chunk)))
             :sentinel (lambda (process event)
                         (unless (process-live-p process)
                           (che-repl--process-ended session process event))))
            session)
        (error
         (setf (che-repl-session-status session) 'failed
               (che-repl-session-updated-at session) (che-repl--timestamp-ms))
         (che-repl-save)
         (signal (car err) (cdr err)))))))

(cl-defun che-repl-start (che-session-or-id adapter-id directory)
  "Start ADAPTER-ID for CHAT-SESSION-OR-ID in canonical DIRECTORY."
  (let* ((che-id (if (stringp che-session-or-id)
                      che-session-or-id
                    (che-session-id che-session-or-id)))
         (existing (che-repl-for-che-session che-id))
         (directory (file-name-as-directory
                     (file-truename (expand-file-name directory)))))
    (when (and existing
               (not (eq (che-repl-session-status existing) 'closed)))
      (signal 'che-repl-state-error
              (list "chat session already owns a REPL"
                    (che-repl-session-id existing))))
    (let* ((now (che-repl--timestamp-ms))
           (session
            (che-repl-session-create
             :id (che-repl--new-id "repl")
             :che-session-id che-id
             :adapter-id adapter-id
             :directory directory
             :generation 1
             :status 'starting
             :created-at now :updated-at now :transactions nil)))
      ;; Prove adapter and backend availability before selecting durable state.
      (let ((adapter (che-repl-adapter adapter-id))
            (che-session
             (or (and (boundp 'che-tool-caller-current-session)
                      che-tool-caller-current-session)
                 (and (boundp 'che--current-session)
                      che--current-session)
                 (ignore-errors (che-session-get che-id)))))
        (unless (funcall (che-repl-adapter-availability-function adapter))
          (signal 'che-repl-adapter-unavailable (list adapter-id)))
        (if (and (fboundp 'che-approval-local-execution-p)
                 (che-approval-local-execution-p che-session))
            (che-execution-get-backend 'local)
          (che-execution-backend-for-policy 'build)))
      (puthash (che-repl-session-id session) session che-repl--sessions)
      (puthash che-id (che-repl-session-id session) che-repl--selected)
      (condition-case err
          (progn
            (che-repl--start-process session)
            (che-repl--emit session 'repl-created)
            session)
        (error
         (remhash (che-repl-session-id session) che-repl--sessions)
         (remhash che-id che-repl--selected)
         (signal (car err) (cdr err)))))))

(defun che-repl--begin-transaction (session transaction done fail)
  "Start TRANSACTION for SESSION, wiring task callbacks DONE and FAIL."
  (unless (eq (che-repl-session-status session) 'idle)
    (signal 'che-repl-state-error
            (list "REPL is not idle" (che-repl-session-status session))))
  (let ((process (che-repl--active-process session)))
    (unless process
      (signal 'che-repl-state-error (list "REPL process is not live")))
    (setf (che-repl-transaction-status transaction) 'running
          (che-repl-transaction-started-at transaction) (che-repl--timestamp-ms)
          (che-repl-transaction-done-function transaction) done
          (che-repl-transaction-fail-function transaction) fail
          (che-repl-transaction-parser-state transaction) 'waiting-begin
          (che-repl-transaction-parser-buffer transaction) ""
          (che-repl-transaction-diagnostic transaction) ""
          (che-repl-session-active-transaction session) transaction
          (che-repl-session-status session) 'busy
          (che-repl-session-updated-at session) (che-repl--timestamp-ms))
    (che-repl-save)
    (che-repl--emit session 'repl-eval-started transaction)
    (condition-case err
        (let* ((adapter
                (che-repl-adapter (che-repl-session-adapter-id session)))
               (wire (funcall (che-repl-adapter-submit-function adapter)
                              session transaction
                              (or (che-repl-transaction-wire-code transaction)
                                  (che-repl-transaction-code transaction)))))
          (process-send-string process wire)
          (setf (che-repl-transaction-wire-code transaction) nil))
      (error
       (let ((message (error-message-string err)))
         (setf (che-repl-transaction-status transaction) 'failed
               (che-repl-transaction-ended-at transaction)
               (che-repl--timestamp-ms)
               (che-repl-transaction-done-function transaction) nil
               (che-repl-transaction-fail-function transaction) nil
               (che-repl-transaction-wire-code transaction) nil
               (che-repl-session-active-transaction session) nil
               (che-repl-session-status session) 'failed
               (che-repl-session-updated-at session) (che-repl--timestamp-ms))
         (che-repl-save)
         (che-repl--emit session 'repl-eval-failed transaction
                          `((reason . ,message)))
         (funcall fail message))))
    :async))

(defun che-repl-eval (session-or-id code &optional observer)
  "Queue CODE for SESSION-OR-ID and return its durable task.

When OBSERVER is non-nil, call it with STATUS, VALUE and the durable
transaction after task completion."
  (let* ((session (if (che-repl-session-p session-or-id)
                      session-or-id
                    (or (che-repl-get session-or-id)
                        (signal 'che-repl-error
                                (list "unknown REPL" session-or-id)))))
         (bounded (che-repl--bounded-tail code che-repl-code-limit))
         (transaction-id (che-repl--new-id "repl-tx"))
         (task-id (che-repl--new-id "repl-task"))
         (now (che-repl--timestamp-ms))
         (transaction
          (che-repl-transaction-create
           :id transaction-id :task-id task-id
           :code (car bounded) :code-truncated-p (cdr bounded)
           :wire-code code
           :output "" :status 'queued :created-at now))
         (task
          (che-task-create
           :id task-id :kind 'repl-eval
           :title (format "%s REPL input"
                          (che-repl-session-adapter-id session))
           :session-id (che-repl-session-che-session-id session)
           :source 'repl
           :resources
           (list (list :key (concat "repl:" (che-repl-session-id session))
                       :mode 'write))
           :payload `((replId . ,(che-repl-session-id session))
                      (transactionId . ,transaction-id)))))
    (when (memq (che-repl-session-status session) '(closed failed interrupted))
      (signal 'che-repl-state-error
              (list "REPL requires reset" (che-repl-session-status session))))
    (when (>= (seq-count
               (lambda (transaction)
                 (memq (che-repl-transaction-status transaction)
                       '(queued running)))
               (che-repl-session-transactions session))
              (max 1 che-repl-history-limit))
      (signal 'che-repl-state-error
              (list "REPL input queue is full" che-repl-history-limit)))
    (setf (che-repl-session-transactions session)
          (append (che-repl-session-transactions session) (list transaction))
          (che-repl-session-updated-at session) now)
    (che-repl--trim-history session)
    (che-repl-save)
    (che-repl--emit session 'repl-eval-queued transaction)
    (che-task-submit
     task
     (lambda (_task done fail _needs-attention)
       (che-repl--begin-transaction
        session transaction
        (lambda (result)
          (funcall done result)
          (when observer (funcall observer 'completed result transaction)))
        (lambda (error)
          (funcall fail error)
          (when observer (funcall observer 'failed error transaction)))))
     (lambda (_task reason)
       (che-repl--cancel-transaction session transaction reason)))
    task))

(defun che-repl--cancel-transaction (session transaction reason)
  "Cancel TRANSACTION in SESSION without racing its durable task terminal state."
  (when (memq (che-repl-transaction-status transaction) '(queued running))
    (let ((running (eq (che-repl-transaction-status transaction) 'running)))
      (setf (che-repl-transaction-status transaction) 'interrupted
            (che-repl-transaction-ended-at transaction) (che-repl--timestamp-ms)
            (che-repl-transaction-done-function transaction) nil
            (che-repl-transaction-fail-function transaction) nil
            (che-repl-transaction-wire-code transaction) nil)
      (when (and running
                 (eq transaction
                     (che-repl-session-active-transaction session)))
        (when-let ((process (che-repl--active-process session)))
          (interrupt-process process t))
        (setf (che-repl-session-active-transaction session) nil
              (che-repl-session-status session) 'interrupted))
      (setf (che-repl-session-updated-at session) (che-repl--timestamp-ms))
      (che-repl-save)
      (che-repl--emit session 'repl-eval-interrupted transaction
                       `((reason . ,(or reason "interrupted"))))))
  transaction)

(defun che-repl-interrupt (session-or-id &optional reason)
  "Interrupt active work for SESSION-OR-ID with optional REASON."
  (let* ((session (if (che-repl-session-p session-or-id)
                      session-or-id
                    (or (che-repl-get session-or-id)
                        (signal 'che-repl-error
                                (list "unknown REPL" session-or-id)))))
         (transaction (che-repl-session-active-transaction session)))
    (unless transaction
      (signal 'che-repl-state-error (list "REPL has no active input")))
    (let ((task (che-task-get (che-repl-transaction-task-id transaction))))
      (if (and task (not (che-task-terminal-p task)))
          (che-task-cancel (che-task-id task)
                            (or reason "REPL input interrupted"))
        (che-repl--cancel-transaction session transaction reason)))
    session))

(defun che-repl--cancel-pending-transactions (session reason)
  "Cancel every queued or running transaction in SESSION for REASON."
  ;; Reverse order keeps the active task holding the serialization resource
  ;; until every queued successor has become terminal.
  (dolist (transaction (reverse
                        (copy-sequence
                         (che-repl-session-transactions session))))
    (when (memq (che-repl-transaction-status transaction) '(queued running))
      (let ((task (che-task-get (che-repl-transaction-task-id transaction))))
        (if (and task (not (che-task-terminal-p task)))
            (che-task-cancel (che-task-id task) reason)
          (che-repl--cancel-transaction session transaction reason))))))

(defun che-repl--stop-process (session reason)
  "Stop SESSION's complete execution tree for REASON."
  (setf (che-repl-session-expected-stop-p session) t)
  (unwind-protect
      (when-let ((record (and (che-repl-session-execution-id session)
                              (che-execution-get
                               (che-repl-session-execution-id session)))))
        (when (che-execution-live-p record)
          (che-execution-cancel record reason)))
    (setf (che-repl-session-expected-stop-p session) nil
          (che-repl-session-token session) nil
          (che-repl-session-active-transaction session) nil)))

(defun che-repl-reset (session-or-id)
  "Replace SESSION-OR-ID's process with a fresh isolated generation."
  (let ((session (if (che-repl-session-p session-or-id)
                     session-or-id
                   (or (che-repl-get session-or-id)
                       (signal 'che-repl-error
                               (list "unknown REPL" session-or-id))))))
    (when (eq (che-repl-session-status session) 'closed)
      (signal 'che-repl-state-error (list "closed REPL cannot reset")))
    (che-repl--cancel-pending-transactions session "REPL reset")
    (setf (che-repl-session-status session) 'starting)
    (che-repl--stop-process session "REPL reset")
    (cl-incf (che-repl-session-generation session))
    (setf (che-repl-session-updated-at session) (che-repl--timestamp-ms))
    (che-repl--start-process session)
    (che-repl--emit session 'repl-reset)
    session))

(defun che-repl-close (session-or-id)
  "Close SESSION-OR-ID and terminate its complete process tree."
  (let ((session (if (che-repl-session-p session-or-id)
                     session-or-id
                   (or (che-repl-get session-or-id)
                       (signal 'che-repl-error
                               (list "unknown REPL" session-or-id))))))
    (unless (eq (che-repl-session-status session) 'closed)
      (che-repl--cancel-pending-transactions session "REPL closed")
      (setf (che-repl-session-status session) 'closed)
      (che-repl--stop-process session "REPL closed")
      (setf (che-repl-session-updated-at session) (che-repl--timestamp-ms))
      (remhash (che-repl-session-che-session-id session) che-repl--selected)
      (che-repl-save)
      (che-repl--emit session 'repl-closed))
    session))

(defun che-repl-ui-projection (che-session-or-id)
  "Return a bounded work-shelf projection for CHAT-SESSION-OR-ID."
  (when-let ((session (che-repl-for-che-session che-session-or-id)))
    (unless (eq (che-repl-session-status session) 'closed)
      (let* ((transactions (che-repl-session-transactions session))
             (recent (last transactions (min 5 (length transactions))))
             (active (che-repl-session-active-transaction session)))
        (list :id (che-repl-session-id session)
              :adapter (che-repl-session-adapter-id session)
              :directory (che-repl-session-directory session)
              :generation (che-repl-session-generation session)
              :status (che-repl-session-status session)
              :active-transaction (and active
                                       (che-repl-transaction-id active))
              :transactions recent)))))

(defun che-repl-initialize ()
  "Install adapters and reconcile durable state without starting processes."
  (che-repl-install-default-adapters)
  (che-repl-load))

(provide 'che-repl)
;;; che-repl.el ends here
