;;; che-session-store.el --- Ordered Session write ownership -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Spec 059 production activation.  One registered writer owns each canonical
;; Session journal.  A Session mutation computes a detached candidate against
;; the last committed revision, queues it, and is published only after a commit
;; acknowledgement.  A pending candidate is not committed Session state and
;; cannot authorize an effect.  Loading this module starts no worker.

;;; Code:

(require 'cl-lib)
(require 'json)

(require 'che-session-writer)

(defvar che-session-store--stores (make-hash-table :test #'equal)
  "Registered storage owners, keyed by store directory and Session id.")

(defvar che-session-store--counter 0
  "Monotonic counter for detached candidate identities.")

(defvar che-session-store--acknowledged (make-hash-table :test #'equal)
  "Committed journal acknowledgement per store key in this runtime.

The entry is written only by a completed admission, and it is the boundary a
later admission is bound to: a digest recomputed from whatever bytes are on disk
now cannot agree with an acknowledgement this runtime recorded earlier.")

(defconst che-session-store-pending-limit 64
  "Maximum unsettled candidates one Session store queues before refusal.")

(defconst che-session-store-committed-ledger-limit 64
  "Bounded number of committed candidates one store reports.")

(cl-defstruct (che-session-store-candidate (:constructor che-session-store--candidate-create))
  "One detached candidate and its ordered publication."
  id kind revision digest publish continuation status handle
  ;; BASE-REVISION is the owned candidate-chain revision this candidate was
  ;; computed against, CONTEXT its opaque Task/Run/profile/observer context,
  ;; SEALED the caller's immutable logical snapshot and INTENT the staged
  ;; delta.  A commit adopts SEALED/INTENT; a live caller object never is one.
  base-revision context sealed intent publication-check
  bytes run-id dispatched dispatch-cancel preparation preparation-timer preparation-deadline preparation-cancel preparation-expires (controls nil))

(cl-defstruct (che-session-store-handle (:constructor che-session-store--handle-create))
  "Detached observation of one candidate outcome."
  id session-id kind status value reason observers revision published)

(cl-defstruct (che-session-store (:constructor che-session-store--create))
  "One owned writer for one canonical Session journal."
  key session-id directory runtime writer revision candidates payloads frozen
  committed adopted publication publication-timer publication-deadline publication-cancel settlements drain-timer)

(defun che-session-store--copy-detached (value &optional string-copies)
  "Copy all mutable durable containers in VALUE into separate ownership.
Unlike `copy-tree', this also copies strings, vectors, records and hash tables.
Shared strings of at least1024 characters use one private copy; optional
STRING-COPIES belongs only to the current traversal, never a cross-call cache.
Process and other opaque runtime identities remain atomic; they do not become
new owners merely because a durable projection mentions them."
  (when (and (null string-copies)
             (or (consp value) (vectorp value) (recordp value) (hash-table-p value)))
    (setq string-copies (make-hash-table :test #'eq)))
  (cond
   ((stringp value)
    (if (or (null string-copies) (< (length value) 1024)) (copy-sequence value)
      (or (gethash value string-copies)
          (let ((copy (copy-sequence value)))
            (puthash value copy string-copies)
            copy))))
   ((consp value)
    ;; A history's length must not become recursive evaluation depth.
    (let* ((head (cons nil nil)) (target head) (source value)
           (slow value) (advance-slow nil))
      (while (consp source)
        (setcar target (che-session-store--copy-detached (car source) string-copies))
        (setq source (cdr source))
        (when advance-slow (setq slow (cdr slow)))
        (setq advance-slow (not advance-slow))
        (when (and (consp source) (eq source slow))
          (error "Cyclic Session snapshot list"))
        (when (consp source)
          (setcdr target (cons nil nil))
          (setq target (cdr target))))
      (setcdr target (che-session-store--copy-detached source string-copies))
      head))
   ((or (vectorp value) (recordp value))
    (let ((copy (copy-sequence value)))
      (dotimes (index (length copy))
        (aset copy index (che-session-store--copy-detached (aref value index) string-copies)))
      copy))
   ((hash-table-p value)
    (let ((copy (copy-hash-table value)))
      (clrhash copy)
      (maphash (lambda (key item)
                 (puthash (che-session-store--copy-detached key string-copies)
                          (che-session-store--copy-detached item string-copies) copy))
               value)
      copy))
   (t value)))

;; ------------------------------------------------------------------
;; Owner Registry
;; ------------------------------------------------------------------

(defun che-session-store--key (directory session-id)
  "Return the registry key for SESSION-ID below DIRECTORY."
  (cons (file-name-as-directory (expand-file-name directory))
        (copy-sequence session-id)))

(defun che-session-store--assert-owner (store)
  "Require STORE to be the registered owner of its Session."
  (unless (and store
               (eq store (gethash (che-session-store-key store) che-session-store--stores)))
    (error "Session storage owner is not registered")))

(defun che-session-store-get (directory session-id)
  "Return this runtime's registered store for SESSION-ID below DIRECTORY."
  (gethash (che-session-store--key directory session-id) che-session-store--stores))

(defun che-session-store-open (session-id directory &optional runtime)
  "Open the owned asynchronous writer for SESSION-ID below DIRECTORY.

RUNTIME defaults to this Emacs instance.  An already registered live owner for
the same Session is reused; a frozen one is refused until it is reconciled
rather than appended beside."
  (unless (and (stringp session-id) (< 0 (length session-id) 257)
               (string-match-p "\\`[A-Za-z0-9_-]+\\'" session-id)
               (stringp directory) (file-name-absolute-p directory))
    (error "Invalid Session storage owner request"))
  (let* ((key (che-session-store--key directory session-id))
         (existing (gethash key che-session-store--stores)))
    (cond
     (existing
      (when (che-session-store-frozen existing)
        (error "Session storage is frozen for reconciliation"))
      existing)
     (t
      (let ((store (che-session-store--create
                    :key key :session-id (copy-sequence session-id) :directory (car key)
                    :runtime (copy-sequence (or runtime che-session-writer--runtime))
                    :revision 0 :candidates nil :payloads (make-hash-table :test #'equal))))
        (puthash key store che-session-store--stores)
        (condition-case err
            (setf (che-session-store-writer store)
                  (che-session-writer-open session-id (car key) (che-session-store-runtime store)))
          (error (remhash key che-session-store--stores)
                 (signal (car err) (cdr err))))
        store)))))

(defun che-session-store-frozen-p (store)
  "Return non-nil when STORE is frozen for reconciliation."
  (and store (che-session-store-frozen store)))

(defun che-session-store--freeze (store reason)
  "Freeze STORE with REASON after an unresolved write; never replay."
  (unless (che-session-store-frozen store)
    (setf (che-session-store-frozen store) (copy-sequence reason))))

(defun che-session-store-inspect (store)
  "Return a bounded, body-free status projection of STORE."
  (when (and store (che-session-store-session-id store))
    (let ((writer (che-session-writer-inspect (che-session-store-writer store))))
      (list :session-id (copy-sequence (che-session-store-session-id store))
            :status (plist-get writer :status)
            :frozen (che-session-store-frozen store)
            :revision (che-session-store-revision store)
            :pending-jobs (+ (length (che-session-store-candidates store))
                             (if (che-session-store-publication store) 1 0))
            :preparation-pending
            (seq-count (lambda (candidate) (che-session-store-candidate-preparation candidate))
                       (che-session-store-candidates store))
            :publication-pending (and (che-session-store-publication store) t)
            :deferred-ack-count (length (che-session-store-settlements store))
            :job-id (plist-get writer :job-id)
            :pending-bytes (plist-get writer :pending-bytes)
            :sent-bytes (plist-get writer :sent-bytes)
            :elapsed (plist-get writer :elapsed)
            :pending-limit che-session-store-pending-limit
            :adopted (che-session-store--copy-detached (che-session-store-adopted store))
            :payloads (hash-table-count (che-session-store-payloads store))))))

(defun che-session-store-close (store)
  "Close only STORE's owned writer and release its registry entry.

A pending commit that was never acknowledged stays unresolved: its candidate is
reported cancelled and is never published."
  (when (and store (eq store (gethash (che-session-store-key store) che-session-store--stores)))
    (remhash (che-session-store-key store) che-session-store--stores)
    (che-session-store--freeze store "Session storage closed before a pending commit")
    (when (che-session-store-publication store)
      (let ((candidate (che-session-store-publication store)))
        (che-session-store--finish-publication
         store candidate (che-session-store-handle-value
                          (che-session-store-candidate-handle candidate)) 'refused)))
    (when (timerp (che-session-store-drain-timer store))
      (cancel-timer (che-session-store-drain-timer store)))
    (setf (che-session-store-drain-timer store) nil)
    (dolist (candidate (che-session-store-candidates store))
      (che-session-store--settle store candidate 'cancelled nil))
    (when (timerp (che-session-store-drain-timer store))
      (cancel-timer (che-session-store-drain-timer store)))
    (setf (che-session-store-drain-timer store) nil
          (che-session-store-settlements store) nil)
    (che-session-writer-close (che-session-store-writer store))))

(defun che-session-store-close-all ()
  "Close every store owned by this runtime."
  (interactive)
  (mapc #'che-session-store-close (hash-table-values che-session-store--stores)))

;; ------------------------------------------------------------------
;; Detached Contracts
;; ------------------------------------------------------------------

(defun che-session-store-handle-done-p (handle)
  "Return non-nil once HANDLE's outcome is known."
  (and handle (not (eq (che-session-store-handle-status handle) 'queued))))

(defun che-session-store-handle-committed-p (handle)
  "Return non-nil when HANDLE has settled with physical commit evidence."
  (and handle (eq (che-session-store-handle-status handle) 'committed)))

(defun che-session-store-handle-published-p (handle)
  "Return HANDLE's successful live publication observation, never effect authority."
  (and (che-session-store-handle-committed-p handle)
       (che-session-store-handle-published handle)))

(defun che-session-store-handle-then (handle observer)
  "Call OBSERVER with HANDLE once, when its outcome is known.

An observer reports a local storage outcome.  It is not a lifecycle publication
and must not dispatch an external effect; use the submission's continuation for
anything that may only run after a commit."
  (unless (functionp observer) (error "Invalid Session storage observer"))
  (if (eq (che-session-store-handle-status handle) 'queued)
      (push observer (che-session-store-handle-observers handle))
    (funcall observer handle))
  handle)

(defun che-session-store--notify (handle status value)
  "Report STATUS and VALUE on HANDLE exactly once."
  (when (and handle (eq (che-session-store-handle-status handle) 'queued))
    (setf (che-session-store-handle-status handle) status
          (che-session-store-handle-value handle) value)
    (let ((observers (prog1 (che-session-store-handle-observers handle)
                       (setf (che-session-store-handle-observers handle) nil))))
      (dolist (observer observers)
        (condition-case err
            (funcall observer handle)
          (error (message "Session storage observer failed: %s" (error-message-string err))))))))

(defun che-session-store--invoke (candidate phase value)
  "Run CANDIDATE's PHASE callback with VALUE and its handle.

PHASE is `publish' or `continuation'.  A failed publication keeps the dependent
continuation closed instead of authorizing an effect on unfinished publication.
Return non-nil when the phase ran or was absent, nil when it failed."
  (let ((function (if (eq phase 'publish)
                      (che-session-store-candidate-publish candidate)
                    (che-session-store-candidate-continuation candidate))))
    (if (null function)
        t
      (condition-case err
          (progn (funcall function value
                          (che-session-store-candidate-handle candidate))
                 t)
        (error (message "Session storage %s callback failed: %s"
                        phase (error-message-string err))
               nil)))))

(defun che-session-store--acknowledged-digest (value)
  "Return the digest VALUE acknowledges, when it carries one."
  (cond
   ((and (stringp value) (che-session-store--sha256-p value)) value)
   ((and (consp value) (proper-list-p value)
         (che-session-store--sha256-p (cdr (assq 'sha256 value))))
    (cdr (assq 'sha256 value)))
   ((and (consp value) (proper-list-p value)
         (che-session-store--sha256-p (cdr (assq 'digest value))))
    (cdr (assq 'digest value)))))

(defun che-session-store--acknowledgement-conflicts-p (candidate value)
  "Return non-nil when VALUE acknowledges bytes other than CANDIDATE's sealed ones."
  (let ((acknowledged (che-session-store--acknowledged-digest value))
        (digest (che-session-store-candidate-digest candidate)))
    (and acknowledged digest (not (equal acknowledged digest)))))

(defvar che-session-store-publication-timeout 30
  "Owned asynchronous publication verification deadline, at most120seconds.")

(defun che-session-store--drain-settlements (store)
  "Advance one retained ACK, yielding between ordered publications."
  (setf (che-session-store-drain-timer store) nil)
  (when (and (not (che-session-store-publication store))
             (che-session-store-settlements store))
    (let ((entry (pop (che-session-store-settlements store))))
      (che-session-store--settle store (nth 0 entry) (nth 1 entry) (nth 2 entry) t))))

(defun che-session-store--schedule-settlements (store)
  "Schedule one owned next-ACK callback, without opening an effect boundary."
  (when (and (che-session-store-settlements store)
             (not (che-session-store-publication store))
             (not (che-session-store-drain-timer store)))
    (condition-case nil
        (setf (che-session-store-drain-timer store)
              (run-at-time 0 nil #'che-session-store--drain-settlements store))
      (error
       (che-session-store--freeze store "publication ACK scheduling failed")
       (let ((entries (prog1 (che-session-store-settlements store)
                        (setf (che-session-store-settlements store) nil))))
         (dolist (entry entries)
           (che-session-store--settle store (nth 0 entry) 'indeterminate (nth 2 entry))))))))

(defun che-session-store--defer-control (store admission refusal)
  "Join ADMISSION before the current publication's ordinary continuation.
REFUSAL observes failure without granting effect authority. Return owned cleanup.
This is a transient intent, never a writer job or a committed control handle."
  (che-session-store--assert-owner store)
  (let* ((candidate (che-session-store-publication store))
         (handle (and candidate (che-session-store-candidate-handle candidate))))
    (unless (and candidate (not (che-session-store-frozen-p store))
                 (eq (che-session-store-handle-status handle) 'queued)
                 (functionp admission) (functionp refusal))
      (error "No owned publication can defer this control"))
    (when (>= (length (che-session-store-candidate-controls candidate))
              che-session-store-pending-limit)
      (error "Publication control queue is full"))
    (let ((intent (vector t admission refusal)))
      (setf (che-session-store-candidate-controls candidate)
            (append (che-session-store-candidate-controls candidate) (list intent)))
      (che-session-store-handle-then
       handle
       (lambda (result)
         (when (aref intent 0)
           (let ((failed (aref intent 2)))
             (aset intent 0 nil) (aset intent 1 nil) (aset intent 2 nil)
             (setf (che-session-store-candidate-controls candidate)
                   (delq intent (che-session-store-candidate-controls candidate)))
             (funcall failed result)))))
      (lambda ()
        (aset intent 0 nil) (aset intent 1 nil) (aset intent 2 nil)
        (setf (che-session-store-candidate-controls candidate)
              (delq intent (che-session-store-candidate-controls candidate)))))))

(defun che-session-store--admit-controls (store candidate)
  "Admit CANDIDATE's owned intents in order after adoption, before continuation."
  (let ((valid t) (handle (che-session-store-candidate-handle candidate)))
    (while (and valid (che-session-store-candidate-controls candidate))
      (let* ((intent (pop (che-session-store-candidate-controls candidate)))
             (admit (aref intent 1)) (refuse (aref intent 2)) (active (aref intent 0)))
        ;; Revoke the slot before calling code that can reenter the store.
        (aset intent 0 nil) (aset intent 1 nil) (aset intent 2 nil)
        (when active
          (condition-case err
              (progn
                (che-session-store--assert-owner store)
                (when (che-session-store-frozen-p store) (error "Control owner frozen"))
                (funcall admit)
                ;; A reentrant control can close or replace its own store.
                ;; Recheck before another control or the ordinary continuation.
                (che-session-store--assert-owner store)
                (when (che-session-store-frozen-p store) (error "Control owner revoked")))
            (error
             (setq valid nil)
             (setf (che-session-store-handle-reason handle)
                   (concat "control admission failed: " (error-message-string err)))
             (che-session-store--freeze store "control admission failed after publication")
             (condition-case nil (funcall refuse handle) (error nil)))))))
    valid))

(defun che-session-store--finish-publication (store candidate value verdict)
  "Settle the exact owned verification once; late completions are inert."
  (when (eq candidate (che-session-store-publication store))
    (when (timerp (che-session-store-publication-timer store))
      (cancel-timer (che-session-store-publication-timer store)))
    (let ((deadline (che-session-store-publication-deadline store))
          (cleanup (che-session-store-publication-cancel store))
          (cleaned t))
    (setf (che-session-store-publication-timer store) nil
          (che-session-store-publication-deadline store) nil
          (che-session-store-publication-cancel store) nil
          (che-session-store-publication store) nil)
    (when cleanup
      (condition-case nil (funcall cleanup) (error (setq cleaned nil))))
    (let* ((handle (che-session-store-candidate-handle candidate))
           (verified (and cleaned (eq verdict 'verified)
                          (or (null deadline) (< (float-time) deadline))
                          (not (che-session-store-frozen-p store))
                          (eq store (gethash (che-session-store-key store)
                                            che-session-store--stores))))
           (published (and verified
                           (che-session-store--invoke candidate 'publish value))))
      (setf (che-session-store-handle-published handle) published)
      (cond
       ((not published)
        (let ((reason (concat (if verified "publication failed after commit"
                               "publication verification failed after commit")
                             (when-let* ((detail (che-session-store-handle-reason handle)))
                               (concat ": " detail)))))
          (che-session-store--freeze store reason)
          (setf (che-session-store-handle-reason handle) reason)))
       ((or (che-session-store-frozen-p store)
            (not (eq store (gethash (che-session-store-key store) che-session-store--stores))))
        (setf (che-session-store-handle-reason handle)
              "publication owner revoked before continuation"))
       ((not (che-session-store--admit-controls store candidate)) nil)
       ((not (che-session-store--invoke candidate 'continuation value))
        (che-session-store--freeze store "continuation failed after commit")
        (setf (che-session-store-handle-reason handle) "continuation failed after commit")))
      (che-session-store--notify handle 'committed value)))
    (che-session-store--schedule-settlements store)
    (che-session-store--dispatch-ready store)))

(defun che-session-store--verify-publication (store candidate value)
  "Start the owned check; install its cleanup before any inline completion."
  (setf (che-session-store-publication store) candidate
        (che-session-store-handle-value (che-session-store-candidate-handle candidate)) value)
  (let ((check (che-session-store-candidate-publication-check candidate)))
    (if (null check)
        (che-session-store--finish-publication store candidate value 'verified)
      (let ((inside t) resolved verdict)
        (condition-case nil
            (progn
              (setf (che-session-store-publication-deadline store)
                    (+ (float-time) che-session-store-publication-timeout)
                    (che-session-store-publication-timer store)
                    (run-at-time che-session-store-publication-timeout nil
                                 #'che-session-store--finish-publication
                                 store candidate value 'refused))
              (let ((cleanup
                     (funcall check value (che-session-store-candidate-handle candidate)
                              (lambda (outcome)
                                (unless resolved
                                  (setq resolved t verdict outcome)
                                  (unless inside
                                    (che-session-store--finish-publication
                                     store candidate value verdict)))))))
                (unless (or (null cleanup) (functionp cleanup))
                  (error "Invalid publication verifier cleanup"))
                (if (eq candidate (che-session-store-publication store))
                    (setf (che-session-store-publication-cancel store) cleanup)
                  (when cleanup (funcall cleanup))))
              (setq inside nil)
              (when resolved
                (che-session-store--finish-publication store candidate value verdict)))
          (error
           (setq inside nil)
           (che-session-store--finish-publication store candidate value 'refused)))))))

(defun che-session-store--settle (store candidate status value &optional draining)
  "Record CANDIDATE's terminal STATUS, then publish in write order.
DRAINING identifies an ACK taken from the owned FIFO settlement queue."
  (when (eq (che-session-store-candidate-status candidate) 'queued)
    (unless (eq status 'committed)
      (che-session-store--clear-preparation candidate))
    (when (and (not (che-session-store-publication store))
               (or draining (che-session-store-frozen-p store)))
      (let ((retained (seq-find (lambda (entry) (eq (car entry) candidate))
                                (che-session-store-settlements store))))
        (when retained
          (setq status (nth 1 retained) value (nth 2 retained))
          (setf (che-session-store-settlements store)
                (delq retained (che-session-store-settlements store))))))
    (if (or (che-session-store-publication store)
            (and (not draining) (not (che-session-store-frozen-p store))
                 (or (che-session-store-settlements store)
                     (che-session-store-drain-timer store))))
        (progn
          (unless (seq-find (lambda (entry) (eq (car entry) candidate))
                            (che-session-store-settlements store))
            (setf (che-session-store-settlements store)
                  (append (che-session-store-settlements store) (list (list candidate status value)))))
          (che-session-store--schedule-settlements store))
      (when (eq (che-session-writer-status (che-session-store-writer store))
              'indeterminate)
      (che-session-store--freeze store "unresolved storage owner"))
    (when (and (eq status 'committed) (che-session-store-frozen-p store))
      ;; A later physical ACK cannot reopen a failed publication boundary.
      (setq status 'indeterminate))
    (when (and (eq status 'committed)
               (not (eq (car (che-session-store-candidates store)) candidate)))
      ;; The queued writer commits in order, so a commit for anything but the
      ;; oldest unsettled candidate is unresolved storage.  It must not publish
      ;; and must not authorize that candidate's continuation.
      (che-session-store--freeze store "commit overtook an unsettled predecessor")
      (setq status 'indeterminate))
    (when (and (eq status 'committed)
               (che-session-store--acknowledgement-conflicts-p candidate value))
      ;; The acknowledged bytes are not this candidate's sealed bytes, so this
      ;; commit cannot adopt it.  That is unresolved storage, not a publication.
      (che-session-store--freeze store
                                 "commit acknowledgement does not match the sealed candidate")
      (setq status 'indeterminate))
    (when (and (eq status 'committed)
               (che-session-store-journal-mutation-kind-p
                (che-session-store-candidate-kind candidate))
               (not (= (che-session-store-candidate-revision candidate)
                       (1+ (che-session-store-revision store)))))
      ;; A journal mutation commits exactly the successor of the committed
      ;; revision.  Anything else is unresolved storage, never a publication.
      (che-session-store--freeze store
                                 "journal mutation does not succeed the committed revision")
      (setq status 'indeterminate))
    (setf (che-session-store-candidate-status candidate) status)
    (setf (che-session-store-candidates store)
          (delq candidate (che-session-store-candidates store)))
    (cond
     ((eq status 'committed)
      (when (che-session-store-journal-mutation-kind-p
             (che-session-store-candidate-kind candidate))
        (setf (che-session-store-revision store)
              (che-session-store-candidate-revision candidate)))
      (che-session-store--record-commit store candidate)
      (setf (che-session-store-handle-revision
             (che-session-store-candidate-handle candidate))
            (che-session-store-candidate-revision candidate))
      (che-session-store--verify-publication store candidate value))
     ((eq status 'indeterminate)
      (che-session-store--freeze store "unresolved storage commit")
      (setf (che-session-store-handle-reason
             (che-session-store-candidate-handle candidate))
            (che-session-store-frozen store))
      (when (eq (che-session-store-candidate-kind candidate) 'put-result)
        (remhash (che-session-store-candidate-digest candidate)
                 (che-session-store-payloads store))))
     (t
      (when (eq (che-session-store-candidate-kind candidate) 'put-result)
        (remhash (che-session-store-candidate-digest candidate)
                 (che-session-store-payloads store)))))
    (unless (eq status 'committed)
      (che-session-store--notify (che-session-store-candidate-handle candidate) status value)
      (che-session-store--schedule-settlements store)))))

;; ------------------------------------------------------------------
;; Full Result References
;; ------------------------------------------------------------------

(defun che-session-store--assert-references (store references)
  "Refuse REFERENCES whose payload this store has not queued for production."
  (unless (vectorp references) (error "Invalid Session result references"))
  (seq-doseq (reference references)
    (when reference
      (unless (che-session-store-reference-valid-p store reference)
        (error "Invalid Session result reference"))
      (let ((digest (cdr (assq 'sha256 reference)))
            (run-id (cdr (assq 'runId reference))))
        (unless (equal (gethash digest (che-session-store-payloads store)) run-id)
          (error "Session result reference before its payload producer"))))))

(defun che-session-store--sha256-p (value)
  "Return non-nil when VALUE is a lowercase 64-character SHA-256 digest."
  (and (stringp value) (string-match-p "\\`[0-9a-f]\\{64\\}\\'" value)))

(defun che-session-store-reference-valid-p (store reference)
  "Return non-nil when REFERENCE is an immutable full result reference in STORE.

A reference carries only the owning Session, producing Run, lowercase SHA-256
digest and exact UTF-8 byte count.  A malformed, foreign or non-integer
descriptor is refused rather than interpreted."
  (and store (listp reference) (= (length reference) 4)
       (null (cl-set-exclusive-or (mapcar #'car reference)
                                  '(sessionId runId sha256 bytes)))
       (equal (cdr (assq 'sessionId reference)) (che-session-store-session-id store))
       (let ((run-id (cdr (assq 'runId reference))))
         (and (stringp run-id) (< 0 (length run-id) 257)))
       (che-session-store--sha256-p (cdr (assq 'sha256 reference)))
       (let ((bytes (cdr (assq 'bytes reference))))
         (and (integerp bytes) (<= 0 bytes)))))

(defun che-session-store-admit-result (store run-id bytes &optional continuation observer)
  "Queue exact UTF-8 payload BYTES for RUN-ID and return its immutable descriptor.

The payload producer is queued before the descriptor can be referenced, so the
ordered writer commits it before any referencing Session checkpoint.  A refused
or failed producer leaves no referenceable payload and returns nil.  A supplied
CONTINUATION runs at most once, after the commit, and receives the descriptor.
OBSERVER receives the owned producer handle on admission, even on refusal."
  (che-session-store--assert-owner store)
  (unless (and (stringp bytes) (stringp run-id) (< 0 (length run-id) 257))
    (error "Invalid Session result payload producer"))
  (let* ((data (encode-coding-string bytes 'utf-8-unix))
         (descriptor (list (cons 'sessionId (copy-sequence (che-session-store-session-id store)))
                           (cons 'runId (copy-sequence run-id))
                           (cons 'sha256 (secure-hash 'sha256 data))
                           (cons 'bytes (length data))))
         (handle (che-session-store-submit
                  store 'put-result data
                  :run-id run-id
                  :continuation
                  (and continuation
                       (lambda (_value settled)
                         (funcall continuation descriptor settled))))))
    (when observer (funcall observer handle))
    (if (eq (che-session-store-handle-status handle) 'refused)
        ;; A refused producer leaves nothing referenceable.
        nil
      (puthash (cdr (assq 'sha256 descriptor)) (copy-sequence run-id)
               (che-session-store-payloads store))
      descriptor)))

(defun che-session-store-resolve-results (store run-id references &optional continuation)
  "Resolve ordered REFERENCES for RUN-ID in the owned worker.

CONTINUATION receives the resolved vector of strings or nil after the owned
worker verified owner, size, hash and encoding."
  (che-session-store-submit store 'resolve-results (vconcat references)
                            :run-id run-id :continuation continuation))

;; ------------------------------------------------------------------
;; Committed Authority, Backpressure And Adoption
;; ------------------------------------------------------------------

(defun che-session-store-journal-mutation-kind-p (kind)
  "Return non-nil when KIND writes the canonical Session journal.

Only these kinds write the state record that carries the durable
revision, so only these advance it.  A result payload or a read job
commits inside its own store and writes no journal record, so it
neither carries nor advances a revision."
  (memq kind '(append-jsonl replace-jsonl)))

(defun che-session-store--recorded-revision (entry)
  "Return the journal revision ENTRY records in its committed storage context.

ENTRY is the state record the mutation writes, either as staged data
or as parsed committed bytes; both carry the same closed storage
context, so one accessor reads both.  A record that records none, or
records something other than a non-negative integer, returns nil
rather than a guessed number."
  (let* ((metadata (cdr (assq 'metadata entry)))
         (context (cdr (assq (intern che-session-store-context-key) metadata)))
         (revision (and (listp context) (cdr (assq 'revision context)))))
    (and (integerp revision) (<= 0 revision) revision)))

(defun che-session-store--staged-journal-revision (kind sealed intent)
  "Return the journal revision KIND's staged records record, or nil.

A replace stages its whole view; an append stages its delta.  The
state record the mutation writes must record exactly the revision the
candidate claims in INTENT, so an inconsistent or revision-free
candidate is refused instead of being written with a number a reader
would have to infer later."
  (let* ((record (if (eq kind 'replace-jsonl)
                     (plist-get (plist-get sealed :view) :state)
                   (car (last (plist-get sealed :entries)))))
         (recorded (and (equal (cdr (assq 'type record)) "state")
                        (che-session-store--recorded-revision record)))
         (claimed (plist-get intent :revision)))
    (and (integerp recorded) (equal recorded claimed) recorded)))

(defun che-session-store--record-commit (store candidate)
  "Append CANDIDATE's commit to STORE's bounded committed ledger."
  (let ((entry (list :id (che-session-store-candidate-id candidate)
                     :kind (che-session-store-candidate-kind candidate)
                     :revision (che-session-store-candidate-revision candidate))))
    (setf (che-session-store-committed store)
          (last (cons entry (che-session-store-committed store))
                che-session-store-committed-ledger-limit))))

(defun che-session-store-committed-revision (store)
  "Return the revision STORE has committed to its canonical journal."
  (and store (che-session-store-revision store)))

(defun che-session-store-established-p (store)
  "Return non-nil when STORE's canonical journal is known committed.

A never-used store cannot distinguish an absent journal from one written by
another process, so it is not established until it adopts a validated baseline
or commits at least once."
  (and store (or (che-session-store-adopted store)
                 (< 0 (che-session-store-revision store)))))

(defun che-session-store-adopted-baseline (store)
  "Return STORE's adopted committed baseline, when it attached to one."
  (and store (che-session-store--copy-detached (che-session-store-adopted store))))

(defun che-session-store-committed-ledger (store)
  "Return STORE's bounded committed ledger, oldest first."
  (and store (che-session-store--copy-detached (che-session-store-committed store))))

(defun che-session-store-handle-revision-committed (handle)
  "Return HANDLE's acknowledged committed revision, or nil when none was.
The revision is recorded as soon as a commit acknowledgement is accepted, so a
candidate's publish callback can read it before observers are notified."
  (and handle (che-session-store-handle-revision handle)))

(defun che-session-store--assert-committed (handle what)
  "Require HANDLE to be committed before WHAT acts on the committed revision."
  (unless (che-session-store-handle-committed-p handle)
    (error "Session storage is not committed; refusing %s" what))
  (che-session-store-handle-revision handle))

(defun che-session-store-pending (store)
  "Return the number of candidates STORE has queued but not settled."
  (+ (length (che-session-store-candidates store))
     (if (che-session-store-publication store) 1 0)))

(defun che-session-store-pending-intents (store)
  "Return STORE's staged, uncommitted intents in write order.

A staged intent is pending writing, not committed Session state: it has not been
published and cannot authorize an effect.  Committing a candidate removes its
intent from this list and adopts it into the committed view instead."
  (and store (mapcar (lambda (candidate) (che-session-store-candidate-intent candidate))
                     (che-session-store-candidates store))))

(defun che-session-store-accepting-p (store)
  "Return non-nil when STORE may queue another candidate right now."
  (and store (not (che-session-store-frozen store))
       (not (che-session-store-publication store))
       (< (che-session-store-pending store) che-session-store-pending-limit)))

(defun che-session-store--pending-candidate (store handle)
  "Return HANDLE's unsettled candidate in STORE, if any."
  (seq-find (lambda (candidate)
              (eq (che-session-store-candidate-handle candidate) handle))
            (che-session-store-candidates store)))

(defun che-session-store-cancel (store handle)
  "Invalidate HANDLE's queued candidate and its successors without replaying.

A wholly queued job is cancelled and stays unpublished.  Cancelling the job a
worker is already writing freezes the store: those bytes are unresolved
storage, not a failed write to replay. An acknowledged verification may be
revoked; its physical commit remains recorded. Its writer job is not cancelled."
  (che-session-store--assert-owner store)
  (when (che-session-store-frozen store)
    (error "Session storage is frozen for reconciliation"))
  (if (and (che-session-store-publication store)
           (eq handle (che-session-store-candidate-handle
                       (che-session-store-publication store))))
      (progn
        (che-session-store--finish-publication
         store (che-session-store-publication store)
         (che-session-store-handle-value handle) 'refused)
        handle)
    (let ((candidate (che-session-store--pending-candidate store handle))
        (writer (che-session-store-writer store)))
    (unless candidate
      (error "Session storage candidate is not pending"))
    (if (eq (che-session-store-candidate-dispatched candidate) 'submitting)
        ;; No real transport identity is bound yet. Retain the request until
        ;; admission, which occurs before this job can send any frame.
        (setf (che-session-store-candidate-dispatch-cancel candidate) t)
      ;; Writer cancellation invokes callbacks synchronously and can remove the
      ;; predecessor. Capture the dependent suffix before that callback boundary.
      (let ((suffix (copy-sequence (memq candidate (che-session-store-candidates store)))))
        (when (che-session-store-candidate-dispatched candidate)
          (che-session-writer-cancel writer (che-session-store-handle-id handle)))
        (dolist (pending suffix)
          (che-session-store--settle store pending 'cancelled nil))
        (when (eq (plist-get (che-session-writer-inspect writer) :status) 'indeterminate)
          (che-session-store--freeze store "cancelled an active Session write"))))
    handle)))

(defun che-session-store--plist-keys (plist)
  "Return the keys of PLIST."
  (let (keys)
    (while plist
      (push (car plist) keys)
      (setq plist (cddr plist)))
    keys))

(defconst che-session-store-journal-suffix ".jsonl"
  "Canonical suffix of one Session journal below its registered root.")

(defconst che-session-store-context-key "sessionStoreContext"
  "Committed journal metadata key holding a Session's storage context.")

(defun che-session-store-journal-path (directory session-id)
  "Return the canonical journal path of SESSION-ID below DIRECTORY.

The target is derived only from the registered Session root and the Session
identity; a caller, model field or worker acknowledgement never selects it."
  (unless (and (stringp session-id) (< 0 (length session-id) 257)
               (string-match-p "\\`[A-Za-z0-9_-]+\\'" session-id)
               (stringp directory) (file-name-absolute-p directory))
    (error "Invalid Session journal target"))
  (expand-file-name (concat session-id che-session-store-journal-suffix)
                    (file-name-as-directory (expand-file-name directory))))

(defun che-session-store--journal-field (record name)
  "Return field NAME of JSON RECORD, accepting symbol or string keys."
  (and (listp record)
       (cdr (or (assq name record) (assoc (symbol-name name) record)))))

(defconst che-session-store-context-fields
  '(revision runId taskId profileId capabilitySnapshotId observer)
  "Closed committed storage context fields one journal state record may carry.")

(defconst che-session-store-observers '("running" "pause" "hold" "stop")
  "Closed observer interruptions a committed storage context may record.")

(defconst che-session-store-read-statuses '("complete" "conflict" "unknown" "refused")
  "Closed admission statuses one journal read summary may report.")

(defun che-session-store--summary-field (summary name)
  "Return field NAME of bounded read SUMMARY, accepting symbol or string keys."
  (and (listp summary)
       (cdr (or (assq name summary) (assoc (symbol-name name) summary)))))

(defun che-session-store--read-context (context)
  "Return the closed committed recovery CONTEXT a read summary carries.

Every value was read back from committed bytes by the owned reader.  This second
validation keeps the closed field set authoritative on this side of the pipe; an
unknown field or a malformed value makes the whole context unusable rather than
partially trusted."
  (let (result)
    (dolist (pair (if (listp context) context nil))
      (unless (consp pair)
        (error "Session read context is not a record"))
      (let ((key (car pair))
            (value (cdr pair)))
        (cond
         ((eq key 'revision)
          (unless (and (integerp value) (<= 0 value))
            (error "Session read context revision is not a non-negative integer"))
          (setq result (plist-put result :revision value)))
         ((memq key '(runId taskId profileId capabilitySnapshotId))
          (unless (or (null value)
                      (and (stringp value) (< 0 (length value) 257)))
            (error "Session read context identity is not a bounded string"))
          (when value
            (setq result
                  (plist-put result
                             (cdr (assq key '((runId . :run-id)
                                              (taskId . :task-id)
                                              (profileId . :profile)
                                              (capabilitySnapshotId
                                               . :capability-snapshot))))
                             (copy-sequence value)))))
         ((eq key 'observer)
          (unless (or (null value) (member value che-session-store-observers))
            (error "Session read context observer is not a closed interruption"))
          (when value
            (setq result (plist-put result :observer (copy-sequence value)))))
         ((null value) nil)
         (t (error "Session read context has an unknown field")))))
    result))

(defun che-session-store--read-result (summary)
  "Return the bounded read SUMMARY as this module's admission plist.

The status is the read's own: complete, conflict, unknown or refused.  Only
complete is an admissible journal; an unknown read is never upgraded to one."
  (unless (listp summary)
    (error "Session read summary is not a record"))
  (let ((status (che-session-store--summary-field summary 'status))
        (reason (che-session-store--summary-field summary 'reason))
        (records (che-session-store--summary-field summary 'records)))
    (unless (member status che-session-store-read-statuses)
      (error "Session read summary reports an unknown status"))
    (list :status (intern status)
          :reason (and (stringp reason) (copy-sequence reason))
          :digest (che-session-store--summary-field summary 'sha256)
          :bytes (che-session-store--summary-field summary 'bytes)
          :revision (che-session-store--summary-field summary 'revision)
          :chain (che-session-store--summary-field summary 'chain)
          :complete (equal status "complete")
          :projection (when (equal status "complete")
                        (che-session-store--summary-field summary 'projection))
          :construction (when (equal status "complete")
                          (che-session-store--summary-field summary 'construction))
          :context (che-session-store--read-context
                    (che-session-store--summary-field summary 'context))
          :records (list :header (or (cdr (assq 'header records)) 0)
                         :state (or (cdr (assq 'state records)) 0)
                         :message (or (cdr (assq 'message records)) 0)
                         :unrecorded (or (cdr (assq 'unrecorded records)) 0)))))

(defun che-session-store--expectation-json (expectation)
  "Return EXPECTATION as the one closed captured-baseline request object.

The request that crosses to the worker holds exactly `sha256', `bytes',
`revision' and `context'.  Identity is required rather than optional: the
context must name the Run the baseline was captured under.  A request with an
unknown field, or without a bounded Run identity, is refused here instead of
being sent as a weaker baseline."
  (unless (and (listp expectation) (proper-list-p expectation))
    (error "Invalid Session admission expectation"))
  (let ((known '(:digest :bytes :revision :run-id :task-id :profile
                 :capability-snapshot :observer)))
    (unless (cl-subsetp (che-session-store--plist-keys expectation) known)
      (error "Invalid Session admission expectation")))
  (let ((digest (plist-get expectation :digest))
        (bytes (plist-get expectation :bytes))
        (revision (plist-get expectation :revision))
        (run-id (plist-get expectation :run-id))
        (observer (plist-get expectation :observer)))
    (unless (che-session-store--sha256-p digest)
      (error "Invalid Session admission expectation digest"))
    (unless (and (integerp bytes) (<= 0 bytes))
      (error "Invalid Session admission expectation size"))
    (unless (and (integerp revision) (<= 0 revision))
      (error "Invalid Session admission expectation revision"))
    (unless (and (stringp run-id) (< 0 (length run-id) 257))
      (error "Invalid Session admission expectation Run identity"))
    (unless (or (null observer) (member observer che-session-store-observers))
      (error "Invalid Session admission expectation observer"))
    (dolist (name '(:task-id :profile :capability-snapshot))
      (let ((value (plist-get expectation name)))
        (unless (or (null value) (and (stringp value) (< 0 (length value) 257)))
          (error "Invalid Session admission expectation identity"))))
    (list (cons 'sha256 digest)
          (cons 'bytes bytes)
          (cons 'revision revision)
          (cons 'context
                (delq nil
                      (list (cons 'runId (copy-sequence run-id))
                            (let ((value (plist-get expectation :task-id)))
                              (and value (cons 'taskId (copy-sequence value))))
                            (let ((value (plist-get expectation :profile)))
                              (and value (cons 'profileId (copy-sequence value))))
                            (let ((value (plist-get expectation :capability-snapshot)))
                              (and value (cons 'capabilitySnapshotId
                                               (copy-sequence value))))
                            (and observer
                                 (cons 'observer (copy-sequence observer)))))))))

(defun che-session-store-expectation-committed (session-id directory)
  "Return this runtime's committed-acknowledgement baseline for SESSION-ID.

This is the boundary inside this runtime that was captured outside any read: the
digest, size, revision and context of the journal this runtime last
acknowledged for SESSION-ID below DIRECTORY.  A session with no acknowledgement
signals, so a caller cannot substitute a digest it recomputed from the bytes
under test."
  (let ((acknowledged (gethash (che-session-store--key directory session-id)
                               che-session-store--acknowledged)))
    (unless (and (listp acknowledged) (plist-get acknowledged :digest))
      (error "Session storage has no committed acknowledgement to bind"))
    (list :digest (plist-get acknowledged :digest)
          :bytes (plist-get acknowledged :bytes)
          :revision (plist-get acknowledged :revision)
          :run-id (plist-get (plist-get acknowledged :context) :run-id)
          :task-id (plist-get (plist-get acknowledged :context) :task-id)
          :profile (plist-get (plist-get acknowledged :context) :profile)
          :capability-snapshot
          (plist-get (plist-get acknowledged :context) :capability-snapshot)
          :observer (plist-get (plist-get acknowledged :context) :observer))))

(defun che-session-store-read (store expectation callback)
  "Resolve the canonical journal through STORE's owned asynchronous reader.

EXPECTATION is the sealed captured baseline; CALLBACK receives the bounded
admission result exactly once.  The owned worker performs the disk read, the
full-journal JSON parse and the digest computation, so this runtime never reads,
parses or hashes the journal on behalf of an admission."
  (che-session-store--assert-owner store)
  (unless (functionp callback)
    (error "Invalid Session read callback"))
  (when (che-session-store-frozen store)
    (error "Session storage is frozen for reconciliation"))
  (let ((payload (che-session-store--expectation-json expectation)))
    (che-session-writer-read
     (che-session-store-writer store) payload
     (lambda (value)
       (funcall callback
                (if (eq (plist-get value :status) 'committed)
                    (che-session-store--read-result (plist-get value :value))
                  (list :status (if (eq (plist-get value :status) 'cancelled)
                                    'cancelled 'indeterminate)
                        :complete nil :context nil
                        :reason "Session read did not complete")))))))

(defun che-session-store-adopt-async (session-id directory expectation callback
                                                &optional runtime)
  "Admit SESSION-ID's committed journal through this runtime's owned reader.

EXPECTATION is the captured baseline: the digest, size, revision and context
identity captured before this read at a boundary that is not this read.  The
store queues nothing, publishes nothing and authorizes no effect until the
owned reader has returned a complete result that matches it; a conflict or an
unknown result closes the store instead of adopting a journal.  Only a complete
result installs the journal's own revision and context, and the admission
records whether it was bound to this runtime's committed acknowledgement or to
the supplied captured baseline.  Adoption replays no finished tool."
  (unless (functionp callback)
    (error "Invalid Session adoption callback"))
  (che-session-store--expectation-json expectation)
  (let* ((key (che-session-store--key directory session-id))
         (acknowledged (gethash key che-session-store--acknowledged)))
    (when (gethash key che-session-store--stores)
      (error "Session storage already has an owner in this runtime"))
    (when (and (listp acknowledged) (plist-get acknowledged :digest)
               (not (equal (plist-get acknowledged :digest)
                           (plist-get expectation :digest))))
      (error "Session storage committed acknowledgement does not match"))
    (let* ((store (che-session-store-open session-id directory runtime))
           (settled nil)
           (finish
            (lambda (admission)
              (unless settled
                (setq settled t)
                (if (plist-get admission :complete)
                    (progn
                      (setq admission
                            (append admission
                                    (list :verified-from
                                          (if acknowledged
                                              'committed-acknowledgement
                                            'captured-baseline))))
                      (setf (che-session-store-revision store)
                            (or (plist-get admission :revision) 0))
                      (setf (che-session-store-adopted store)
                            (che-session-store--copy-detached
                             (cl-loop for (key value) on admission by #'cddr
                                      unless (memq key '(:projection :construction)) append (list key value))))
                      ;; The acknowledgement this runtime keeps is the boundary a
                      ;; later admission is bound to.
                      (puthash key
                               (che-session-store--copy-detached
                                (list :digest (plist-get admission :digest)
                                      :bytes (plist-get admission :bytes)
                                      :revision (plist-get admission :revision)
                                      :context (plist-get admission :context)))
                               che-session-store--acknowledged)
                      (funcall callback store admission))
                  (progn
                    (che-session-store-close store)
                    (funcall callback nil admission)))))))
      (condition-case err
          (che-session-store-read store expectation finish)
        (error (che-session-store-close store)
               (signal (car err) (cdr err))))
      store)))

;; ------------------------------------------------------------------
;; Ordered Submission
;; ------------------------------------------------------------------

(defun che-session-store--pending-mutations (store)
  "Return STORE's uncommitted journal mutation candidates, in write order.

A payload or read job commits inside its own store and writes no journal record,
so it neither carries nor reserves a journal revision."
  (and store
       (seq-filter (lambda (candidate)
                     (che-session-store-journal-mutation-kind-p
                      (che-session-store-candidate-kind candidate)))
                   (che-session-store-candidates store))))

(defun che-session-store--next-revision (store)
  "Return the journal revision STORE assigns to its next mutation candidate."
  (+ (che-session-store-revision store) 1
     (length (che-session-store--pending-mutations store))))

(defun che-session-store--chain-continuation (store continuation)
  "Join CONTINUATION after STORE's last pending journal publication.
Return non-nil if joined.  No sealed bytes or observer handle are changed.
The original continuation runs first; its failure keeps this dependent closed."
  (che-session-store--assert-owner store)
  (unless (functionp continuation)
    (error "Invalid dependent Session continuation"))
  (when (che-session-store-frozen-p store)
    (error "Dependent Session owner is frozen"))
  (when-let* ((candidate (car (last (che-session-store--pending-mutations store)))))
    (unless (eq 'queued (che-session-store-candidate-status candidate))
      (error "Dependent Session candidate is not queued"))
    (let ((original (che-session-store-candidate-continuation candidate)))
      (setf (che-session-store-candidate-continuation candidate)
            (lambda (value handle)
              (when original (funcall original value handle))
              (che-session-store--assert-owner store)
              (unless (che-session-store-frozen-p store)
                (funcall continuation value handle)))))
    t))

(defun che-session-store-base-revision (store)
  "Return the last owned candidate-chain revision of STORE.

A new candidate must be computed against exactly this revision, because a commit
adopts the state derived from it; a candidate computed against any other
revision is a stale derivation and is refused rather than queued."
  (and store (1- (che-session-store--next-revision store))))

(defun che-session-store--refuse (handle reason)
  "Report HANDLE as refused with REASON without dropping the staged input."
  (setf (che-session-store-handle-status handle) 'refused
        (che-session-store-handle-reason handle) (copy-sequence reason))
  (che-session-store--notify handle 'refused nil)
  handle)

(defvar che-session-store-preparation-timeout 30
  "Owned byte preparation deadline, at most120seconds.")

(defun che-session-store--clear-preparation (candidate)
  "Revoke CANDIDATE's preparation once; return whether cleanup succeeded."
  (let ((cleanup (che-session-store-candidate-preparation-cancel candidate))
        (cleaned t))
    (dolist (timer (list (che-session-store-candidate-preparation-timer candidate)
                        (che-session-store-candidate-preparation-deadline candidate)))
      (when (timerp timer) (cancel-timer timer)))
    (setf (che-session-store-candidate-preparation candidate) nil
          (che-session-store-candidate-preparation-cancel candidate) nil
          (che-session-store-candidate-preparation-timer candidate) nil
          (che-session-store-candidate-preparation-deadline candidate) nil
          (che-session-store-candidate-preparation-expires candidate) nil)
    (when cleanup
      (condition-case nil (funcall cleanup) (error (setq cleaned nil))))
    cleaned))

(defun che-session-store--refuse-preparation (store candidate reason)
  "Refuse undispatched CANDIDATE and dependent reservations without writing."
  (dolist (pending (copy-sequence (memq candidate (che-session-store-candidates store))))
    (setf (che-session-store-handle-reason (che-session-store-candidate-handle pending)) reason)
    (che-session-store--settle store pending 'refused nil)))

(defun che-session-store--dispatch-ready (store)
  "Dispatch ready candidates in reservation order; never cross a preparation."
  (when (and (not (che-session-store-frozen-p store))
             (not (che-session-store-publication store))
             (eq store (gethash (che-session-store-key store) che-session-store--stores)))
    (catch 'pending
      (dolist (candidate (copy-sequence (che-session-store-candidates store)))
        (unless (and (not (che-session-store-frozen-p store))
                     (not (che-session-store-publication store))
                     (eq store (gethash (che-session-store-key store) che-session-store--stores))
                     (eq (che-session-store-candidate-status candidate) 'queued)
                     (memq candidate (che-session-store-candidates store)))
          (throw 'pending nil))
        (when (or (eq (che-session-store-candidate-dispatched candidate) 'submitting)
                  (che-session-store-candidate-preparation candidate)
                  (seq-find (lambda (entry) (eq candidate (car entry)))
                            (che-session-store-settlements store)))
          (throw 'pending nil))
        (unless (che-session-store-candidate-dispatched candidate)
          ;; Sending can admit nested process/timer events. Reserve the dispatch
          ;; before entering the transport; a nested scan must stop here rather
          ;; than duplicate this job or overtake it with a successor.
          (setf (che-session-store-candidate-dispatched candidate) 'submitting)
          (condition-case err
              (let* ((handle (che-session-store-candidate-handle candidate))
                     (job (che-session-writer-submit
                           (che-session-store-writer store)
                           (che-session-store-candidate-kind candidate)
                           (che-session-store-candidate-bytes candidate)
                           (lambda (value)
                             (che-session-store--settle store candidate
                              (plist-get value :status) (plist-get value :value)))
                           (che-session-store-candidate-run-id candidate)
                           (lambda (identity)
                             (setf (che-session-store-handle-id handle) identity
                                   (che-session-store-candidate-dispatched candidate) t)
                             (cond
                              ((che-session-store-candidate-dispatch-cancel candidate)
                               (setf (che-session-store-candidate-dispatch-cancel candidate) nil)
                               (che-session-store-cancel store handle))
                              ((or (che-session-store-frozen-p store)
                                   (not (eq store (gethash (che-session-store-key store)
                                                         che-session-store--stores)))
                                   (not (eq (che-session-store-candidate-status candidate) 'queued)))
                               (che-session-writer-cancel (che-session-store-writer store) identity)))))))
                (setf (che-session-store-candidate-dispatched candidate) t
                      (che-session-store-candidate-bytes candidate) nil
                      (che-session-store-handle-id handle) job))
            (error
             (che-session-store--refuse-preparation store candidate (error-message-string err))
             (throw 'pending nil))))))))

(defun che-session-store--finish-preparation (store candidate bytes)
  "Accept one exact preparation outcome only while its reservation is owned."
  (when (and (eq 'queued (che-session-store-candidate-status candidate))
             (eq 'running (che-session-store-candidate-preparation candidate))
             (memq candidate (che-session-store-candidates store)))
    (let ((payload (and (stringp bytes) (copy-sequence bytes)))
          (expires (che-session-store-candidate-preparation-expires candidate))
          digest
          (valid (and (stringp bytes) (> (length bytes) 0)
                      (< (float-time) (che-session-store-candidate-preparation-expires candidate))
                      (equal (che-session-store-candidate-revision candidate)
                             (che-session-store--staged-journal-revision
                              (che-session-store-candidate-kind candidate)
                              (che-session-store-candidate-sealed candidate)
                              (che-session-store-candidate-intent candidate)))
                      (not (che-session-store-frozen-p store))
                      (eq store (gethash (che-session-store-key store) che-session-store--stores)))))
      (unless (che-session-store--clear-preparation candidate) (setq valid nil))
      (when valid
        (setq digest (secure-hash 'sha256 (encode-coding-string payload 'utf-8-unix)))
        (let ((expected (plist-get (che-session-store-candidate-sealed candidate) :digest)))
          (when (and expected
                     (not (equal expected digest)))
            (setq valid nil))))
      (setq valid (and valid (< (float-time) expires)
                       (eq 'queued (che-session-store-candidate-status candidate))
                       (memq candidate (che-session-store-candidates store))
                       (not (che-session-store-frozen-p store))
                       (eq store (gethash (che-session-store-key store) che-session-store--stores))))
      (if (not valid)
          (che-session-store--refuse-preparation store candidate "Session byte preparation refused")
        (setf (che-session-store-candidate-bytes candidate) payload
              (che-session-store-candidate-digest candidate) digest)
        (che-session-store--dispatch-ready store)))))

(defun che-session-store--begin-preparation (store candidate)
  "Invoke the registered producer without lending live caller state."
  (setf (che-session-store-candidate-preparation-timer candidate) nil)
  (when (and (eq 'queued (che-session-store-candidate-status candidate))
             (memq candidate (che-session-store-candidates store))
             (functionp (che-session-store-candidate-preparation candidate)))
    (if (or (che-session-store-frozen-p store)
            (not (eq store (gethash (che-session-store-key store) che-session-store--stores))))
        (che-session-store--refuse-preparation store candidate "Session preparation owner revoked")
      (let ((prepare (che-session-store-candidate-preparation candidate))
          (inside t) resolved bytes)
      (setf (che-session-store-candidate-preparation candidate) 'running)
      (condition-case nil
          (progn
            (let ((cleanup
                   (funcall prepare
                            (che-session-store--copy-detached
                             (che-session-store-candidate-sealed candidate))
                            (che-session-store--copy-detached
                             (che-session-store-candidate-intent candidate))
                            (lambda (result)
                              (unless resolved
                                (setq resolved t bytes result)
                                (unless inside
                                  (che-session-store--finish-preparation store candidate bytes)))))))
              (unless (or (null cleanup) (functionp cleanup))
                (error "Invalid Session preparation cleanup"))
              (if (eq 'running (che-session-store-candidate-preparation candidate))
                  (setf (che-session-store-candidate-preparation-cancel candidate) cleanup)
                (when cleanup (funcall cleanup))))
            (setq inside nil)
            (when resolved (che-session-store--finish-preparation store candidate bytes)))
        (error
         (setq inside nil)
         (che-session-store--finish-preparation store candidate nil)))))))

(defun che-session-store--schedule-preparation (store candidate)
  "Schedule owned preparation and its deadline after returning a queued handle."
  (condition-case nil
      (progn
        (unless (and (numberp che-session-store-preparation-timeout)
                     (< 0 che-session-store-preparation-timeout)
                     (<= che-session-store-preparation-timeout 120))
          (error "Invalid Session preparation deadline"))
        (setf (che-session-store-candidate-preparation-expires candidate)
              (+ (float-time) che-session-store-preparation-timeout)
              (che-session-store-candidate-preparation-deadline candidate)
              (run-at-time che-session-store-preparation-timeout nil
                           (lambda ()
                             (when (che-session-store-candidate-preparation candidate)
                               (che-session-store--refuse-preparation store candidate
                                "Session byte preparation deadline exceeded"))))
              (che-session-store-candidate-preparation-timer candidate)
              (run-at-time 0.001 nil #'che-session-store--begin-preparation store candidate)))
    (error (che-session-store--refuse-preparation store candidate
             "Session byte preparation scheduling failed"))))

(cl-defun che-session-store-submit (store kind bytes
                                          &key publish continuation references run-id
                                          publication-check base-revision context sealed intent preparation)
  "Queue a detached KIND candidate with BYTES on STORE's owned writer.

PREPARATION, when provided, requires nil BYTES and a journal mutation. The
store reserves the same queue/revision and invokes it asynchronously with owned
SEALED, INTENT and a once-only byte completion. It returns optional cleanup;
cleanup precedes dispatch even for inline completion. Invalid output, deadline,
cancellation or cleanup failure refuses the reservation and dependent suffix.
Later ready submissions cannot cross it. Frozen input must precede this call;
this facility alone does not prove bounded projection or caller preparation.
PUBLICATION-CHECK receives VALUE, HANDLE and a once-only completion function.
It reports `verified' or `refused'; later ACKs wait behind this check. Its return
is not authority. New preparation refuses while publication is pending.
KIND is one of `append-jsonl', `replace-jsonl', `put-result' or
`resolve-results'.  PUBLISH runs exactly once after a commit acknowledgement and
before CONTINUATION.  CONTINUATION is the candidate's single eligible
continuation; it never runs for a refused, failed, cancelled or indeterminate
candidate.  REFERENCES must already be produced by this store.  A candidate
beyond the explicit queue limit is reported refused, never dropped silently.
SEALED is the caller's immutable logical snapshot and INTENT its staged delta;
they are recorded so a commit adopts exactly what was sealed, never a mutable
caller object.  BASE-REVISION is the owned candidate-chain revision the
candidate was computed against; a candidate whose baseline is not the current
chain head is a stale derivation and is refused rather than queued.  CONTEXT
carries the opaque Task/Run/profile/observer identity it was computed under.
Return a detached result handle.

(fn STORE KIND BYTES &rest OPTIONS)"
  (che-session-store--assert-owner store)
  (when (che-session-store-frozen store)
    (error "Session storage is frozen for reconciliation"))
  (when (che-session-store-publication store)
    (error "Session storage is verifying its committed publication"))
  (unless (and (or (null publication-check) (functionp publication-check))
               (numberp che-session-store-publication-timeout)
               (< 0 che-session-store-publication-timeout)
               (<= che-session-store-publication-timeout 120))
    (error "Invalid Session publication check or deadline"))
  (when base-revision
    (unless (and (integerp base-revision) (<= 0 base-revision)
                 (= base-revision (1- (che-session-store--next-revision store))))
      (error "Session storage baseline is stale")))
  (unless (memq kind '(append-jsonl replace-jsonl put-result resolve-results))
    (error "Invalid Session storage job kind"))
  (unless (or (and (functionp preparation) (null bytes)
                   (che-session-store-journal-mutation-kind-p kind))
              (and (null preparation)
                   (if (eq kind 'resolve-results) (vectorp bytes)
                     (and (stringp bytes)
                          (or (eq kind 'put-result) (> (length bytes) 0))))))
    (error "Invalid Session storage candidate payload"))
  (when (memq kind '(put-result resolve-results))
    (unless (and (stringp run-id) (< 0 (length run-id) 257))
      (error "Missing Run identity")))
  (when references (che-session-store--assert-references store references))
  (when (che-session-store-journal-mutation-kind-p kind)
    ;; A journal mutation records the revision it commits inside the state record
    ;; it writes, and that revision must be exactly the successor of the committed
    ;; chain head.  A candidate that records another number, or none, is refused
    ;; before it queues rather than written with a number a reader would infer.
    (let ((next (che-session-store--next-revision store))
          (staged (che-session-store--staged-journal-revision kind sealed intent)))
      (unless (and (integerp staged) (= staged next))
        (error "Session storage candidate does not record its journal revision"))))
  (let* ((candidate (che-session-store--candidate-create
                     :id (format "candidate-%d" (cl-incf che-session-store--counter))
                     :kind kind
                     :revision (and (che-session-store-journal-mutation-kind-p kind)
                                    (che-session-store--next-revision store))
                     :base-revision base-revision
                     :context (che-session-store--copy-detached context)
                     :sealed (che-session-store--copy-detached sealed)
                     :intent (che-session-store--copy-detached intent)
                     :digest (and (stringp bytes)
                                  (secure-hash 'sha256
                                               (encode-coding-string bytes 'utf-8-unix)))
                     :bytes (che-session-store--copy-detached bytes)
                     :run-id (and run-id (copy-sequence run-id))
                     :preparation preparation
                     :publish publish :publication-check publication-check
                     :continuation continuation :status 'queued))
         (handle (che-session-store--handle-create
                  :id (che-session-store-candidate-id candidate)
                  :session-id (copy-sequence (che-session-store-session-id store))
                  :kind kind :status 'queued)))
    (setf (che-session-store-candidate-handle candidate) handle)
    (if (>= (che-session-store-pending store) che-session-store-pending-limit)
        ;; Explicit backpressure: the staged input is still reported, never
        ;; dropped, and the caller keeps the candidate it prepared.
        (progn
          (che-session-store--refuse handle "Session storage queue limit reached")
          handle)
      (setf (che-session-store-candidates store)
            (append (che-session-store-candidates store) (list candidate)))
      (if preparation
          (che-session-store--schedule-preparation store candidate)
        (che-session-store--dispatch-ready store))
      handle)))

(provide 'che-session-store)
;;; che-session-store.el ends here
