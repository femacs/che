;;; che-agent-failure.el --- Refuse unchanged failed Agent calls -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; A failed tool call is evidence, not an invitation to repeat the same side
;; effect.  This module keeps bounded, digest-only failure state for one Agent
;; run.  A retry is identical only while its normalized call, capability
;; snapshot and semantic evidence revision are all unchanged.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'che-tool-forge)

(defconst che-agent-failure-max-records 32
  "Maximum distinct failed operations retained for one Agent run.")

(cl-defstruct (che-agent-failure-state
               (:constructor che-agent-failure-state-create))
  (semantic-revision 0)
  (records (make-hash-table :test 'equal))
  (order nil)
  stop-reason)

(defun che-agent-failure--stored-value (data key)
  "Return KEY from durable alist DATA."
  (or (cdr (assq key data))
      (cdr (assoc (symbol-name key) data))))

(defun che-agent-failure-state-to-alist (state)
  "Return a JSON-safe durable projection of failure STATE."
  (let (records)
    (dolist (key (che-agent-failure-state-order state))
      (when-let* ((record (gethash key
                                  (che-agent-failure-state-records state))))
        (let ((classification (plist-get record :classification)))
          (push
           `((key . ,key)
             (fingerprint . ,(plist-get record :fingerprint))
             (classificationDomain .
                                   ,(and classification
                                         (symbol-name (car classification))))
             (classificationCode .
                                 ,(and classification
                                       (symbol-name (cdr classification))))
             (evidenceId . ,(plist-get record :evidence-id))
             (semanticRevision .
                               ,(plist-get record :semantic-revision))
             (snapshotId . ,(plist-get record :snapshot-id))
             (repeatCount . ,(or (plist-get record :repeat-count) 0)))
           records))))
    `((semanticRevision .
                       ,(che-agent-failure-state-semantic-revision state))
      (records . ,(vconcat (nreverse records)))
      (stopReason . ,(che-agent-failure-state-stop-reason state)))))

(defun che-agent-failure-state-from-alist (data)
  "Rebuild and validate an Agent failure state from durable DATA."
  (let* ((semantic-revision
          (che-agent-failure--stored-value data 'semanticRevision))
         (stored-records
          (che-agent-failure--stored-value data 'records))
         (stop-reason
          (che-agent-failure--stored-value data 'stopReason))
         (state (che-agent-failure-state-create))
         order)
    (unless (and (integerp semantic-revision) (>= semantic-revision 0)
                 (or (vectorp stored-records) (listp stored-records))
                 (or (null stop-reason) (stringp stop-reason)))
      (error "Invalid durable Agent failure state"))
    (dolist (stored (append stored-records nil))
      (let* ((key (che-agent-failure--stored-value stored 'key))
             (fingerprint
              (che-agent-failure--stored-value stored 'fingerprint))
             (domain
              (che-agent-failure--stored-value stored
                                                 'classificationDomain))
             (code
              (che-agent-failure--stored-value stored
                                                 'classificationCode))
             (evidence
              (che-agent-failure--stored-value stored 'evidenceId))
             (revision
              (che-agent-failure--stored-value stored 'semanticRevision))
             (snapshot
              (che-agent-failure--stored-value stored 'snapshotId))
             (repeat
              (che-agent-failure--stored-value stored 'repeatCount)))
        (unless (and (stringp key) (stringp fingerprint)
                     (or (null domain) (stringp domain))
                     (or (null code) (stringp code))
                     (or (null evidence) (stringp evidence))
                     (integerp revision) (>= revision 0)
                     (or (null snapshot) (stringp snapshot))
                     (integerp repeat) (>= repeat 0)
                     (not (member key order)))
          (error "Invalid durable Agent failure record"))
        (puthash
         key
         (list :fingerprint fingerprint
               :classification
               (and domain code (cons (intern domain) (intern code)))
               :evidence-id evidence
               :semantic-revision revision
               :snapshot-id snapshot
               :repeat-count repeat)
         (che-agent-failure-state-records state))
        (setq order (append order (list key)))))
    (when (> (length order) che-agent-failure-max-records)
      (error "Durable Agent failure state exceeds retention"))
    (setf (che-agent-failure-state-semantic-revision state)
          semantic-revision
          (che-agent-failure-state-order state) order
          (che-agent-failure-state-stop-reason state) stop-reason)
    state))

(defun che-agent-failure--key-name (value)
  "Return a stable sortable name for VALUE."
  (cond ((symbolp value) (symbol-name value))
        ((stringp value) value)
        (t (prin1-to-string value))))

(defun che-agent-failure--alist-p (value)
  "Return non-nil when VALUE has an object-like alist shape."
  (and (listp value)
       (seq-every-p
        (lambda (entry)
          (and (consp entry)
               (let ((key (car entry)))
                 (or (stringp key)
                     (and (symbolp key) (not (keywordp key)))))))
        value)))

(defun che-agent-failure--canonical (value)
  "Return VALUE in a deterministic, printable shape."
  (cond
   ((hash-table-p value)
    (let (entries)
      (maphash (lambda (key item)
                 (push (cons key item) entries))
               value)
      (che-agent-failure--canonical entries)))
   ((vectorp value)
    (mapcar #'che-agent-failure--canonical (append value nil)))
   ((che-agent-failure--alist-p value)
    (mapcar
     (lambda (entry)
       (cons (car entry) (che-agent-failure--canonical (cdr entry))))
     (sort (copy-sequence value)
           (lambda (left right)
             (string< (che-agent-failure--key-name (car left))
                      (che-agent-failure--key-name (car right)))))))
   ((consp value)
    (mapcar #'che-agent-failure--canonical value))
   (t value)))

(defun che-agent-failure--digest (value)
  "Return a stable digest for VALUE."
  (secure-hash
   'sha256
   (encode-coding-string
    (prin1-to-string (che-agent-failure--canonical value)) 'utf-8)))

(defun che-agent-failure--argument (arguments name)
  "Return NAME from tool ARGUMENTS regardless of key representation."
  (or (cdr (assoc name arguments))
      (cdr (assq (intern name) arguments))))

(defun che-agent-failure--operation (call)
  "Return the normalized operation represented by CALL."
  (let* ((arguments (plist-get call :arguments))
         (plan (and (listp arguments)
                    (che-agent-failure--argument
                     arguments "__normalized_plan"))))
    (or (and (listp plan)
             (or (alist-get 'operation plan)
                 (alist-get "operation" plan nil nil #'equal)))
        (and (listp arguments)
             (or (che-agent-failure--argument arguments "operation")
                 (che-agent-failure--argument arguments "action")))
        (plist-get call :name)
        "unknown")))

(defun che-agent-failure--resources (accesses)
  "Return deterministic resource facts for ACCESSES."
  (sort
   (mapcar
    (lambda (access)
      (list (format "%s" (plist-get access :resource))
            (format "%s" (or (plist-get access :mode) 'read))
            (and (plist-get access :exclusive) t)))
    accesses)
   (lambda (left right)
     (string< (prin1-to-string left) (prin1-to-string right)))))

(defun che-agent-failure--tool-schema (tool)
  "Return stable schema facts for forged TOOL."
  (if (null tool)
      '((available . :json-false))
    `((available . t)
      (parameters . ,(che-forged-tool-parameters tool)))))

(defun che-agent-failure--request-facts (call tool accesses)
  "Return stable identity facts for CALL, TOOL and ACCESSES."
  `((tool . ,(or (plist-get call :name) "unknown"))
    (schema . ,(che-agent-failure--digest
                (che-agent-failure--tool-schema tool)))
    (operation . ,(format "%s" (che-agent-failure--operation call)))
    (resources . ,(che-agent-failure--digest
                   (che-agent-failure--resources accesses)))
    (arguments . ,(che-agent-failure--digest
                   (plist-get call :arguments)))))

(defun che-agent-failure--stable-details (result)
  "Return bounded stable failure details derived from RESULT."
  (let ((text (cond ((stringp result) result)
                    ((null result) "")
                    (t (prin1-to-string result)))))
    (setq text (replace-regexp-in-string
                "\\`Evidence ID: [^\n]+\n" "" text))
    (setq text (replace-regexp-in-string
                "\\b[[:xdigit:]]\\{8\\}-[[:xdigit:]-]\\{27,\\}\\b"
                "<uuid>" text t))
    (setq text (replace-regexp-in-string
                "\\b[[:xdigit:]]\\{24,\\}\\b" "<digest>" text t))
    (setq text (replace-regexp-in-string
                "\\b[0-9]\\{7,\\}\\b" "<number>" text t))
    (setq text (string-trim
                (replace-regexp-in-string "[[:space:]]+" " " text)))
    (substring text 0 (min 1024 (length text)))))

(defun che-agent-failure--classification (result)
  "Return normalized domain and code for failed RESULT."
  (let ((text (downcase (che-agent-failure--stable-details result))))
    (cond
     ((string-prefix-p "denied" text) '(authorization . denied))
     ((string-match-p "tool .* not found" text) '(capability . tool-not-found))
     ((string-match-p "tool .* disabled" text) '(capability . tool-disabled))
     ((string-match-p "tool .* unavailable" text) '(capability . tool-unavailable))
     ((string-match-p "stale capability snapshot" text)
      '(capability . stale-snapshot))
     ((string-match-p "checkpoint" text) '(checkpoint . checkpoint-failed))
     ((string-match-p "timed? out\\|timeout" text) '(execution . timeout))
     ((string-match-p "invalid\\|missing required" text)
      '(schema . invalid-arguments))
     ((string-match-p "process failed\\|exitcode" text)
      '(execution . process-failed))
     (t '(tool . failed)))))

(defun che-agent-failure-call-key (call tool accesses)
  "Return normalized retry identity for CALL, TOOL and ACCESSES."
  (che-agent-failure--digest
   (che-agent-failure--request-facts call tool accesses)))

(defun che-agent-failure-fingerprint (call tool accesses result)
  "Return normalized failure fingerprint for CALL and failed RESULT."
  (let ((classification (che-agent-failure--classification result)))
    (che-agent-failure--digest
     (append
      `((domain . ,(car classification))
        (code . ,(cdr classification)))
      (che-agent-failure--request-facts call tool accesses)
      `((details . ,(che-agent-failure--stable-details result)))))))

(defun che-agent-failure--remember-order (state key)
  "Mark KEY newest in STATE and enforce the bounded record count."
  (setf (che-agent-failure-state-order state)
        (cons key (delete key (che-agent-failure-state-order state))))
  (while (> (length (che-agent-failure-state-order state))
            che-agent-failure-max-records)
    (let ((oldest (car (last (che-agent-failure-state-order state)))))
      (remhash oldest (che-agent-failure-state-records state))
      (setf (che-agent-failure-state-order state)
            (butlast (che-agent-failure-state-order state))))))

(defun che-agent-failure-record
    (state call tool accesses result evidence-id snapshot-id)
  "Record failed CALL in STATE with its scoped evidence and SNAPSHOT-ID."
  (let* ((key (che-agent-failure-call-key call tool accesses))
         (record
          (list :fingerprint
                (che-agent-failure-fingerprint call tool accesses result)
                :classification (che-agent-failure--classification result)
                :evidence-id evidence-id
                :semantic-revision
                (che-agent-failure-state-semantic-revision state)
                :snapshot-id snapshot-id
                :repeat-count 0)))
    (puthash key record (che-agent-failure-state-records state))
    (che-agent-failure--remember-order state key)
    record))

(defun che-agent-failure-observe (state kind)
  "Advance STATE when semantic evidence KIND was observed."
  (when (memq kind '(inspection progress))
    (setf (che-agent-failure-state-semantic-revision state)
          (1+ (che-agent-failure-state-semantic-revision state))))
  state)

(defun che-agent-failure--alternatives (classification)
  "Return supported recovery alternatives for CLASSIFICATION."
  (pcase (car classification)
    ('authorization
     "change the operation to the permitted scope, request exact user authorization, or report the blocker")
    ('capability
     "use a tool advertised by the current capability snapshot, change the arguments, or report the missing capability")
    ('schema
     "correct the arguments from the active tool schema or choose another advertised tool")
    ('checkpoint
     "inspect the current workspace state, change the operation, or report the checkpoint blocker")
    (_
     "change the arguments, gather new relevant evidence with another tool, or report the blocker")))

(defun che-agent-failure-check-retry (state call tool accesses snapshot-id)
  "Return a refusal plist when CALL is an unchanged failed retry in STATE."
  (let* ((key (che-agent-failure-call-key call tool accesses))
         (record (gethash key (che-agent-failure-state-records state))))
    (when (and record
               (or (eq (car (plist-get record :classification)) 'authorization)
                   (= (plist-get record :semantic-revision)
                      (che-agent-failure-state-semantic-revision state)))
               (equal (plist-get record :snapshot-id) snapshot-id))
      (let* ((repeat (1+ (or (plist-get record :repeat-count) 0)))
             (fingerprint (plist-get record :fingerprint))
             (evidence (plist-get record :evidence-id))
             (classification (or (plist-get record :classification)
                                 (cons 'tool 'failed)))
             (alternatives (che-agent-failure--alternatives classification))
             (text
              (format
               (concat "Error: Unchanged retry refused locally. "
                       "The same normalized operation already failed. %s Prior evidence ID: %s. "
                       "Supported alternatives: %s.")
               (if (eq (car classification) 'authorization)
                   "Inspection or unrelated progress cannot clear an authorization denial."
                 "No new evidence or capability change was observed.")
               (or evidence "unavailable") alternatives))
             (stop-reason
              (and (>= repeat 3)
                   (format
                    (concat "blocked: unchanged failed operation %s was retried "
                            "%d times without semantic progress")
                    (or (plist-get call :name) "unknown") repeat))))
        (setq record (plist-put record :repeat-count repeat))
        (puthash key record (che-agent-failure-state-records state))
        (when stop-reason
          (setf (che-agent-failure-state-stop-reason state) stop-reason))
        (list :refused t
              :text text
              :fingerprint fingerprint
              :prior-evidence-id evidence
              :repeat-count repeat
              :recovery-hint (and (= repeat 2) text)
              :stop-reason stop-reason)))))

(provide 'che-agent-failure)
;;; che-agent-failure.el ends here
