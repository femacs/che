;;; che-session-restore-builder.el --- Private sliced Session construction -*- lexical-binding: t -*-
;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/
(require 'cl-lib)
(require 'che-session)
(require 'che-session-restore-value)

(cl-defstruct (che-session-restore-builder (:constructor che-session-restore-builder--create))
  codec converter work session header state messages tail results result-tail
  (message-count 0) (result-count 0) bindings binding-tail
  (result-map (make-hash-table :test #'eq))
  (tool-result-ids (make-hash-table :test #'eq)) ready ended closed)

(defun che-session-restore-builder-create (codec)
  "Create a private builder under open CODEC; this grants no Session authority."
  (when (che-session-restore-codec-closed codec) (error "Closed restoration codec"))
  (che-session-restore-builder--create :codec codec))

(defun che-session-restore-builder-close (builder)
  "Revoke BUILDER and release unfinished private runtime values."
  (when (che-session-restore-builder-converter builder)
    (che-session-restore-value-close (che-session-restore-builder-converter builder)))
  (setf (che-session-restore-builder-closed builder) t
        (che-session-restore-builder-converter builder) nil
        (che-session-restore-builder-work builder) nil
        (che-session-restore-builder-session builder) nil
        (che-session-restore-builder-messages builder) nil
        (che-session-restore-builder-tail builder) nil
        (che-session-restore-builder-results builder) nil
        (che-session-restore-builder-result-tail builder) nil
        (che-session-restore-builder-bindings builder) nil
        (che-session-restore-builder-binding-tail builder) nil
        (che-session-restore-builder-result-map builder) (make-hash-table :test #'eq)
        (che-session-restore-builder-tool-result-ids builder) (make-hash-table :test #'eq)
        (che-session-restore-builder-ready builder) nil))

(defun che-session-restore-builder--bounded-object (data limit)
  "Check DATA's closed-schema collection size with at most LIMIT+1 steps."
  (let ((cursor data) (count 0))
    (while (and (consp cursor) (<= count limit))
      (setq cursor (cdr cursor)) (cl-incf count))
    (unless (and (null cursor) (<= count limit)) (error "Excessive restoration object"))))

(defun che-session-restore-builder--map (builder source transform done &optional discard)
  "Map SOURCE through asynchronous TRANSFORM, advancing one member at a time."
  (unless (or (vectorp source) (listp source)) (error "Invalid restoration sequence"))
  (let ((cursor source) (index 0) head tail)
    (cl-labels
        ((next ()
           (if (if (vectorp cursor) (< index (length cursor)) cursor)
               (let ((item (if (vectorp cursor) (aref cursor index) (car cursor))))
                 (cl-incf index)
                 (when (> index 65536) (error "Excessive restoration sequence"))
                 (unless (vectorp cursor) (setq cursor (cdr cursor)))
                 (funcall transform item
                          (lambda (value)
                            (unless discard
                              (let ((cell (list value)))
                                (if tail (setcdr tail cell) (setq head cell))
                                (setq tail cell)))
                            (push #'next (che-session-restore-builder-work builder)))))
             (funcall done head))))
      (push #'next (che-session-restore-builder-work builder)))))

(defun che-session-restore-builder--identity (item done) (funcall done item))

(defun che-session-restore-builder--plist (builder source keyfn done)
  "Convert each SOURCE pair through KEYFN without reversing the resulting plist."
  (let (head tail)
    (che-session-restore-builder--map
     builder source
     (lambda (pair next)
       (unless (and (consp pair) (symbolp (car pair))) (error "Invalid restoration pair"))
       (let* ((cell (list (funcall keyfn pair) (cdr pair)))
              (last (cdr cell)))
         (if tail (setcdr tail cell) (setq head cell))
         (setq tail last))
       (funcall next nil))
     (lambda (_) (funcall done head)) t)))

(defun che-session-restore-builder--tool (builder data done)
  "Normalize one tool DATA with sliced argument-key conversion."
  (che-session-restore-builder--bounded-object data 3)
  (che-session--assert-json-keys data '(id name arguments) "Session tool call")
  (let ((id (alist-get 'id data)) (name (alist-get 'name data)))
    (unless (and (stringp id) (not (string-empty-p id))
                 (stringp name) (not (string-empty-p name))) (error "Invalid restoration tool"))
    (che-session-restore-builder--map
     builder (alist-get 'arguments data)
     (lambda (pair next)
       (unless (and (consp pair) (symbolp (car pair))) (error "Invalid restoration argument"))
       (funcall next (cons (symbol-name (car pair)) (cdr pair))))
     (lambda (arguments) (funcall done (list :id id :name name :arguments arguments))))))

(defun che-session-restore-builder--message (builder data)
  "Build one complete private message, slicing all variable collections."
  (che-session--assert-json-keys data che-session--message-json-keys "Session message")
  (let* ((content (alist-get 'content data))
         (role (cdr (assoc (alist-get 'role data) che-session--message-role-map)))
         (message (make-che-message
                   :id (alist-get 'id data) :role role :content content
                   :timestamp (che-session--parse-timestamp (alist-get 'timestamp data))
                   :parent-id (alist-get 'parentId data)
                   :raw-request (alist-get 'rawRequest data) :raw-response (alist-get 'rawResponse data))))
    (unless (and role (stringp content)) (error "Invalid restoration message content or role"))
    (push (lambda ()
            (when (> (cl-incf (che-session-restore-builder-message-count builder)) 100000)
              (error "Excessive restoration messages"))
            (let ((cell (list message)))
              (if (che-session-restore-builder-tail builder)
                  (setcdr (che-session-restore-builder-tail builder) cell)
                (setf (che-session-restore-builder-messages builder) cell))
              (setf (che-session-restore-builder-tail builder) cell)))
          (che-session-restore-builder-work builder))
    (che-session-restore-builder--map
     builder (alist-get 'branchIds data) #'che-session-restore-builder--identity
     (lambda (value) (setf (che-message-branch-ids message) value)))
    (che-session-restore-builder--map
     builder (alist-get 'toolCalls data)
     (lambda (item done) (che-session-restore-builder--tool builder item done))
     (lambda (value) (setf (che-message-tool-calls message) value)))
    (che-session-restore-builder--plist
     builder (alist-get 'metadata data)
     (lambda (pair)
       (when (eq (car pair) 'tool-call-id)
         (puthash message (cdr pair) (che-session-restore-builder-tool-result-ids builder)))
       (intern (concat ":" (symbol-name (car pair)))))
     (lambda (value) (setf (che-message-metadata message) value)))
    (che-session-restore-builder--map
     builder (alist-get 'contentParts data)
     (lambda (part done)
       (che-session-restore-builder--bounded-object part 8)
       (when (member (alist-get 'type part) '("file" "image"))
         (when (alist-get 'metadata part)
           (che-session-restore-builder--bounded-object (alist-get 'metadata part) 1)
           (che-session-restore-builder--bounded-object
            (alist-get 'provenance (alist-get 'metadata part)) 4)))
       (funcall done (car (che-content-parts-normalize nil (list part)))))
     (lambda (value) (setf (che-message-content-parts message) value)))))

(defun che-session-restore-builder--config (builder source done)
  "Normalize tool config SOURCE through bounded key/member steps."
  (let (head tail)
    (che-session-restore-builder--map
     builder source
     (lambda (pair next)
       (let* ((key (cdr (assoc (symbol-name (car pair)) che-session--tool-config-key-map)))
              (value (cdr pair)))
         (unless key (error "Invalid restoration config key"))
         (cl-labels ((attach (result)
                      (let ((cell (list key result)))
                        (if tail (setcdr tail cell) (setq head cell))
                        (setq tail (cdr cell)))
                      (funcall next nil)))
           (cond
            ((eq value :json-false) (attach nil))
            ((or (vectorp value) (listp value))
             (che-session-restore-builder--map
              builder value
              (lambda (item finish) (funcall finish (che-session--known-symbol item))) #'attach))
            ((and (eq key :profile) (stringp value)) (attach (che-session--known-symbol value)))
            (t (attach value))))))
     (lambda (_) (funcall done head)) t)))

(defun che-session-restore-builder--record (builder data)
  "Accept one already converted private record DATA in strict wire order."
  (pcase (alist-get 'type data)
    ("header"
     (when (che-session-restore-builder-header builder) (error "Duplicate restoration header"))
     (che-session--assert-json-keys data che-session--header-json-keys "Session header")
     (setf (che-session-restore-builder-header builder) t
           (che-session-restore-builder-session builder)
           (make-che-session :id (alist-get 'id data)
                             :created-at (che-session--parse-timestamp (alist-get 'createdAt data)))))
    ("state"
     (unless (and (che-session-restore-builder-header builder)
                  (not (che-session-restore-builder-state builder))) (error "Invalid restoration state order"))
     (che-session--assert-json-keys data che-session--state-json-keys "Session state")
     (let ((session (che-session-restore-builder-session builder))
           (branch (alist-get 'branchId data)) (leaf (alist-get 'leafMessageId data)))
       (unless (and (stringp branch) (not (string-empty-p branch))
                    (or (null leaf) (and (stringp leaf) (not (string-empty-p leaf)))))
         (error "Invalid restoration branch"))
       (setf (che-session-restore-builder-state builder) t
             (che-session-name session) (alist-get 'name data)
             (che-session-updated-at session) (che-session--parse-timestamp (alist-get 'updatedAt data))
             (che-session-model-id session) (che-session--known-symbol (alist-get 'modelId data))
             (che-session-model-name session) (let ((name (alist-get 'modelName data)))
                                               (and (stringp name) (not (string-empty-p name)) name))
             (che-session-parent-session-id session) (alist-get 'parentSessionId data)
             (che-session-branch-id session) branch (che-session-leaf-message-id session) leaf
             (che-session-approval-mode session) (che-session--approval-mode-from-wire (alist-get 'approvalMode data))
             (che-session-metadata session) (alist-get 'metadata data))
       (che-session-restore-builder--map
        builder (alist-get 'summaries data) #'che-session-restore-builder--identity
        (lambda (value) (setf (che-session-summaries session) value)))
       (che-session-restore-builder--config
        builder (alist-get 'toolConfig data) (lambda (value) (setf (che-session-tool-config session) value)))))
    ("message"
     (unless (and (che-session-restore-builder-state builder)
                  (not (che-session-restore-builder-results builder))) (error "Invalid restoration message order"))
     (che-session-restore-builder--message builder data))
    ("resolved-result"
     (unless (che-session-restore-builder-state builder) (error "Restoration result before state"))
     (che-session--assert-json-keys data '(type descriptor content) "Resolved result")
     (let ((descriptor (alist-get 'descriptor data)))
       (che-session-restore-builder--bounded-object descriptor 4)
       (che-session--assert-json-keys descriptor '(sessionId runId sha256 bytes) "Result descriptor")
       (unless (and (equal (alist-get 'sessionId descriptor)
                           (che-session-id (che-session-restore-builder-session builder)))
                    (stringp (alist-get 'runId descriptor))
                    (not (string-empty-p (alist-get 'runId descriptor)))
                    (stringp (alist-get 'content data)))
         (error "Invalid restoration result identity")))
     (cl-incf (che-session-restore-builder-result-count builder))
     (let ((cell (list data)))
       (if (che-session-restore-builder-result-tail builder)
           (setcdr (che-session-restore-builder-result-tail builder) cell)
         (setf (che-session-restore-builder-results builder) cell))
       (setf (che-session-restore-builder-result-tail builder) cell)))
    (_ (error "Unknown restoration record"))))

(defun che-session-restore-builder-submit (builder raw)
  "Submit one RAW record only when BUILDER is idle; retain no read authority."
  (unless (and (not (che-session-restore-builder-closed builder))
               (not (che-session-restore-builder-ended builder))
               (null (che-session-restore-builder-converter builder))
               (null (che-session-restore-builder-work builder))) (error "Busy restoration builder"))
  (unless (and (hash-table-p raw) (<= (hash-table-count raw) 12))
    (error "Invalid restoration record object"))
  (setf (che-session-restore-builder-converter builder)
        (che-session-restore-value-create
         (che-session-restore-builder-codec builder) raw
         (lambda (key value frame)
           (when (eq key 'toolResults)
             (unless (vectorp value) (error "Invalid restoration result vector"))
             (let ((cell (list (cons (che-session-restore-value-context frame "runId") value))))
               (if (che-session-restore-builder-binding-tail builder)
                   (setcdr (che-session-restore-builder-binding-tail builder) cell)
                 (setf (che-session-restore-builder-bindings builder) cell))
               (setf (che-session-restore-builder-binding-tail builder) cell)))))))

(defun che-session-restore-builder--attach (builder done)
  "Bind one result occurrence per advance, leaving durable descriptors intact."
  (let ((bindings (che-session-restore-builder-bindings builder))
        (resolved (che-session-restore-builder-results builder)) refs values run (index 0))
    (cl-labels
        ((next ()
           (cond
            ((and refs (< index (length refs)))
             (let ((ref (aref refs index)))
               (when ref
                 (che-session-restore-builder--bounded-object ref 4)
                 (che-session--assert-json-keys ref '(sessionId runId sha256 bytes) "Result occurrence")
                 (unless (and (equal (alist-get 'sessionId ref)
                                     (che-session-id (che-session-restore-builder-session builder)))
                              (stringp run) (not (string-empty-p run))
                              (equal (alist-get 'runId ref) run) resolved)
                   (error "Missing or foreign restoration occurrence"))
                 (let* ((record (pop resolved)) (descriptor (alist-get 'descriptor record)))
                   (dolist (key '(sessionId runId sha256 bytes))
                     (unless (equal (alist-get key ref) (alist-get key descriptor))
                       (error "Misordered restoration occurrence")))
                   (aset values index (alist-get 'content record))
                   (che-session-remember-result
                    (che-session-restore-builder-session builder) ref
                    (alist-get 'content record))))
               (cl-incf index))
             (push #'next (che-session-restore-builder-work builder)))
            (refs
             (puthash refs values (che-session-restore-builder-result-map builder))
             (setq refs nil values nil)
             (push #'next (che-session-restore-builder-work builder)))
            (bindings
             (let ((binding (pop bindings)))
               (setq run (car binding) refs (cdr binding) index 0
                     values (make-vector (length (cdr binding)) nil)))
             (push #'next (che-session-restore-builder-work builder)))
            (t
             (when resolved (error "Extra restoration result records"))
             (funcall done)))))
      (push #'next (che-session-restore-builder-work builder)))))

(defun che-session-restore-builder-results-for (construction references)
  "Look up privately attached REFERENCES; this grants no execution authority."
  (let* ((table (plist-get construction :result-map))
         (value (and (hash-table-p table) (gethash references table 'missing))))
    (unless (vectorp value) (error "Unattached restoration references"))
    value))

(defun che-session-restore-builder-end (builder)
  "Begin bounded recovery finalization after all records, without publication."
  (unless (and (not (che-session-restore-builder-closed builder))
               (not (che-session-restore-builder-ended builder))
               (che-session-restore-builder-state builder)
               (null (che-session-restore-builder-converter builder))
               (null (che-session-restore-builder-work builder))) (error "Incomplete restoration builder"))
  (setf (che-session-restore-builder-ended builder) t)
  (let ((cursor (che-session-restore-builder-messages builder)) pending assistant
        (satisfied (make-hash-table :test #'equal)) missing tail)
    (cl-labels
        ((finish ()
           (if pending
               (let ((id (plist-get (pop pending) :id)))
                 (unless (gethash id satisfied)
                   (let ((cell (list id)))
                     (if tail (setcdr tail cell) (setq missing cell))
                     (setq tail cell)))
                 (push #'finish (che-session-restore-builder-work builder)))
             (let ((session (che-session-restore-builder-session builder)))
               (setf (che-session-messages session) (che-session-restore-builder-messages builder)
                     (che-session-recovery-state session)
                     (when missing (list :type 'interrupted-tool-run :assistant-message-id assistant
                                         :missing-tool-call-ids missing))
                     (che-session-restore-builder-ready builder) t))))
         (next ()
           (if cursor
               (let ((message (pop cursor)))
                 (pcase (che-message-role message)
                   (:assistant
                    (when (che-message-tool-calls message)
                      (setq pending (che-message-tool-calls message) assistant (che-message-id message)
                            satisfied (make-hash-table :test #'equal))))
                   (:tool
                    (when-let* ((id (gethash message (che-session-restore-builder-tool-result-ids builder))))
                      (puthash id t satisfied))))
                 (push #'next (che-session-restore-builder-work builder)))
             (push #'finish (che-session-restore-builder-work builder)))))
      (che-session-restore-builder--attach
       builder (lambda () (push #'next (che-session-restore-builder-work builder)))))))

(defun che-session-restore-builder-step (builder &optional nodes seconds)
  "Advance at most NODES/default64 under soft SECONDS/default2ms.
Return non-nil when idle; readiness requires end plus complete finalization."
  (condition-case nil
      (let ((limit (or nodes 64)) (budget (or seconds 0.002)) (start (float-time)) (count 0))
        (unless (and (not (che-session-restore-builder-closed builder))
                     (not (che-session-restore-codec-closed (che-session-restore-builder-codec builder)))
                     (integerp limit) (<= 1 limit 64) (numberp budget) (> budget 0))
          (error "Invalid restoration builder budget or lease"))
        (if (che-session-restore-builder-converter builder)
            (when (che-session-restore-value-step (che-session-restore-builder-converter builder) limit budget)
              (let ((data (che-session-restore-value-take (che-session-restore-builder-converter builder))))
                (setf (che-session-restore-builder-converter builder) nil)
                (push (lambda () (che-session-restore-builder--record builder data))
                      (che-session-restore-builder-work builder))))
          (while (and (che-session-restore-builder-work builder) (< count limit)
                      (< (- (float-time) start) budget))
            (funcall (pop (che-session-restore-builder-work builder))) (cl-incf count)))
        (and (null (che-session-restore-builder-converter builder))
             (null (che-session-restore-builder-work builder))))
    (error (che-session-restore-builder-close builder) (error "Restoration builder refused"))))

(defun che-session-restore-builder-take (builder)
  "Take complete private construction once.
The caller must separately verify integrity and publication authority."
  (unless (and (che-session-restore-builder-ready builder)
               (not (che-session-restore-builder-closed builder))
               (not (che-session-restore-codec-closed (che-session-restore-builder-codec builder))))
    (error "Restoration builder incomplete or revoked"))
  (let ((result (list :session (che-session-restore-builder-session builder)
                      :results (che-session-restore-builder-results builder)
                      :message-count (che-session-restore-builder-message-count builder)
                      :result-count (che-session-restore-builder-result-count builder)
                      :result-map (che-session-restore-builder-result-map builder))))
    (che-session-restore-builder-close builder) result))

(provide 'che-session-restore-builder)
;;; che-session-restore-builder.el ends here
