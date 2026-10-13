;;; test-che-session-store.el --- Ordered Session candidate tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-session-store)

(defun che-test-store-wait (predicate)
  "Pump the isolated event loop at the same interval as the batch CLI.
Keep the30-second deadline; a10ms pump artificially delays1ms preparation ticks."
  (with-timeout (30 (ert-fail "Ordered Session storage timeout"))
    (while (not (funcall predicate)) (accept-process-output nil 0.001))))

(defun che-test-store-read (file)
  "Read FILE in this batch harness, never in a storage callback path."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defun che-test-store-close (store)
  "Close STORE's owned worker and pump until this runtime releases ownership."
  (when store
    (let* ((writer (che-session-store-writer store))
           (key (che-session-writer-key writer)))
      (che-session-store-close store)
      (che-test-store-wait
       (lambda ()
         (or (not (gethash key che-session-writer--owners))
             (memq (che-session-writer-status writer)
                   '(indeterminate failed closed))))))))

(defun che-test-store-file-size (file)
  "Return the committed byte size of FILE, as the owned reader reports it."
  (file-attribute-size (file-attributes file)))

(defun che-test-store-admit (id root expectation)
  "Admit ID below ROOT against EXPECTATION and return (STORE . ADMISSION).

Adoption is native and asynchronous: this helper pumps the batch event loop
until the sealed baseline has been resolved exactly once, so the caller reads
the outcome the owned reader produced instead of a value returned by the call."
  (let (result)
    (che-session-store-adopt-async
     id root expectation
     (lambda (store admission) (setq result (cons store admission))))
    (che-test-store-wait (lambda () result))
    (unless (car result)
      (let ((writer (gethash (che-session-store--key root id)
                            che-session-writer--owners)))
        (when (and writer (che-session-writer-closing writer))
          (che-test-store-wait
           (lambda () (not (gethash (che-session-writer-key writer)
                                   che-session-writer--owners)))))))
    result))

(defun che-test-store-field (record name)
  "Return field NAME of JSON RECORD, accepting symbol or string keys."
  (and (listp record)
       (cdr (or (assq name record) (assoc (symbol-name name) record)))))

(defun che-test-store-journal-facts (file)
  "Return the committed revision and digest of FILE, derived independently.

The revision is read from the committed storage context the state records record
and the state count is reported beside it, so a test can state both numbers
without reusing the module under test."
  (let ((bytes (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (insert-file-contents-literally file)
                 (buffer-string)))
        (states 0)
        (recorded nil))
    (dolist (line (split-string (decode-coding-string bytes 'utf-8-unix) "\n"))
      (when (not (string-empty-p line))
        (let* ((record (json-parse-string line :object-type 'alist))
               (metadata (che-test-store-field record 'metadata)))
          (when (and (member (che-test-store-field record 'type) '("state" "state-delta"))
                     (listp metadata))
            (setq states (1+ states))
            (setq recorded
                  (cdr (assq 'revision
                             (cdr (assq 'sessionStoreContext metadata)))))))))
    (list :revision recorded :states states :digest (secure-hash 'sha256 bytes))))

(defmacro che-test-store-isolated (&rest body)
  "Run BODY with fresh owner registries and no automatic Session save."
  `(let ((che-session-store--stores (make-hash-table :test #'equal))
         (che-session-writer--owners (make-hash-table :test #'equal))
         (che-session-auto-save nil))
     ,@body))

(defun che-test-store-file-digest (file)
  "Return the SHA-256 of the exact bytes of FILE."
  (secure-hash 'sha256
               (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (insert-file-contents-literally file)
                 (buffer-string))))

(defun che-test-store-candidate-content (session revision)
  "Return the content a full save of SESSION at REVISION writes."
  (che-session--view-bytes
   (che-session--stamped-view (che-session--logical-view session) revision)))

(defun che-test-store-submit-replace (session store &rest args)
  "Submit SESSION's next staged replace candidate on STORE with ARGS.

The staged record carries the successor of the owned chain head, which is the
revision the candidate claims, so the fixture states the contract instead of
borrowing whichever number a save happened to write."
  (let* ((revision (1+ (che-session-store-base-revision store)))
         (view (che-session--stamped-view (che-session--logical-view session)
                                          revision)))
    (apply #'che-session-store-submit
           store 'replace-jsonl (che-session--view-bytes view)
           :sealed (list :view view)
           :intent (list :kind 'replace-jsonl :revision revision)
           args)))

(defun che-test-store-header-record (id)
  "Return a committed header record naming ID."
  (che-session--header-entry
   (make-che-session :id id :model-id 'gpt-4o :created-at '(27000 0 0 0))))

(defun che-test-store-state-record (revision &optional run-id)
  "Return a committed state record recording REVISION and RUN-ID."
  (let ((entry (che-session--storage-state-entry
                (make-che-session :id "fixture-state" :name "state" :model-id 'gpt-4o
                                  :branch-id "branch-fixture" :created-at '(27000 0 0 0)
                                  :updated-at '(27000 1 0 0))
                (list :run-id run-id))))
    (if revision (che-session--stamp-storage-revision entry revision) entry)))

(defun che-test-store-write-journal (file records)
  "Write RECORDS as complete JSONL lines to FILE."
  (with-temp-file file
    (dolist (record records)
      (insert (json-encode record) "\n"))))

(ert-deftest che-session-store-detached-save-publishes-only-after-commit ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "ordered" 'gpt-4o))
           (file (che-session--file-name (che-session-id session)))
           continued store)
      (unwind-protect
          (progn
            (setq store (che-session-storage session))
            (let ((handle (che-session-save-async
                           session (lambda (_value _handle) (push 'continued continued)))))
              (should-not (che-session-store-handle-done-p handle))
              (should-not (file-exists-p file))
              (should-not (che-session-committed-revision session))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle))
              (should (= 1 (che-session-committed-revision session)))
              (should (equal (che-test-store-read file)
                             (che-test-store-candidate-content session 1)))
              (should (equal '(continued) continued)))
            ;; A later mutation joins the same owner and the same write order.
            (let* ((before (che-test-store-read file))
                   (handle (che-session-save-state-async
                            session (lambda (_value _handle) (push 'state continued)))))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle))
              (should (= 2 (che-session-committed-revision session)))
              (should (= 2 (che-session-store-committed-revision store)))
              (should (= 2 (length (che-session-store-committed-ledger store))))
              (let* ((suffix (substring (che-test-store-read file) (length before)))
                     (record (json-parse-string suffix :object-type 'alist)))
                (should (equal (alist-get 'type record) "state-delta"))
                (should (= (alist-get 'baseRevision record) 1))
                (should (= (alist-get 'revision (alist-get 'sessionStoreContext
                                                           (alist-get 'metadata record))) 2)))
              (should (equal '(state continued) continued)))
            ;; The previous synchronous implementation must not write beside it.
            (should-error (che-session-save session))
            (should-error (che-session-save-state session)))
        (che-test-store-close store))))))

(ert-deftest che-session-store-failed-publication-closes-continuation ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "publication" 'gpt-4o))
           (store (che-session-storage session))
           continued)
      (unwind-protect
          (let ((handle (che-test-store-submit-replace session store
                         :publish (lambda (_value _handle) (error "publication refused"))
                         :continuation (lambda (_value _handle) (setq continued t)))))
            (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
            (should (che-session-store-handle-committed-p handle))
            (should-not continued)
            (should (equal "publication failed after commit"
                           (che-session-store-handle-reason handle)))
            (should (= 1 (che-session-store-committed-revision store))))
        (che-test-store-close store))))))

(ert-deftest che-session-store-queue-limit-refuses-without-dropping ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session-store-pending-limit 1)
           (session (che-session-create "quota" 'gpt-4o))
           (store (che-session-storage session))
           published)
      (unwind-protect
          (let ((first (che-test-store-submit-replace session store
                        :publish (lambda (_value _handle) (push 'first published))))
                (second (che-test-store-submit-replace session store
                         :publish (lambda (_value _handle) (push 'second published)))))
            (should (eq 'refused (che-session-store-handle-status second)))
            (should-not (che-session-store-accepting-p store))
            (should (= 1 (che-session-store-pending store)))
            (che-test-store-wait (lambda () (che-session-store-handle-done-p first)))
            (che-test-store-wait (lambda () published))
            (should (equal '(first) published)))
        (che-test-store-close store))))))

(ert-deftest che-session-store-cancel-invalidates-queued-suffix ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session-store-pending-limit 8)
           (session (che-session-create "cancel" 'gpt-4o))
           (store (che-session-storage session))
           published first second third)
      (unwind-protect
          (progn
            (setq first (che-test-store-submit-replace session store
                         :publish (lambda (_value _handle) (push 'first published))))
            (setq second (che-test-store-submit-replace session store
                          :publish (lambda (_value _handle) (push 'second published))))
            (setq third (che-test-store-submit-replace session store
                         :publish (lambda (_value _handle) (push 'third published))))
            (che-session-store-cancel store second)
            (should (eq 'cancelled (che-session-store-handle-status second)))
            (should (eq 'cancelled (che-session-store-handle-status third)))
            (che-test-store-wait (lambda () (che-session-store-handle-done-p first)))
            (should (che-session-store-handle-committed-p first))
            (should (equal '(first) published))
            (should (zerop (che-session-store-pending store))))
        (che-test-store-close store))))))

(ert-deftest che-session-store-cancel-of-active-write-freezes-store ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "active" 'gpt-4o))
           (record (che-session--stamp-storage-revision
                    `((type . "state") (name . ,(make-string 200000 ?x)))
                    1))
           (seal (list :view (list :state record) :entries nil))
           (store (che-session-storage session))
           (writer (che-session-store-writer store))
           (payload (concat "{\"type\":\"state\",\"name\":\""
                            (make-string 200000 ?x) "\"}\n")))
      (unwind-protect
          (progn
            ;; Admit from a ready native worker, then observe the active job
            ;; synchronously.  Polling can miss the entire active window.
            (che-test-store-wait (lambda () (eq 'idle (che-session-writer-status writer))))
            (let ((handle (che-session-store-submit store 'replace-jsonl payload
                                                   :sealed seal
                                                   :intent (list :kind 'replace-jsonl
                                                                 :revision 1))))
            (should (che-session-writer-active writer))
            (che-session-store-cancel store handle)
            (should (eq 'cancelled (che-session-store-handle-status handle)))
            (should (che-session-store-frozen-p store))
            (should-not (che-session-store-accepting-p store))
            (should-error (che-session-store-submit store 'replace-jsonl payload
                                                   :sealed seal
                                                   :intent (list :kind 'replace-jsonl
                                                                 :revision 1)))))
        (che-test-store-close store))))))

(ert-deftest che-session-store-result-references-and-lossless-resolution ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "results" 'gpt-4o))
           (text "中文\x00\n尾随 \t\n")
           (id (che-session-id session))
           (store (che-session-storage session))
           (stray (list (cons 'sessionId id) (cons 'runId "run-1")
                        (cons 'sha256 (make-string 64 ?b)) (cons 'bytes 3)))
           descriptor resolved failure)
      (unwind-protect
          (progn
            (setq descriptor (che-session-store-admit-result store "run-1" text))
            (should (che-session-store-reference-valid-p store descriptor))
            (should (eq 4 (length descriptor)))
            (should (string-match-p "\\`[0-9a-f]\\{64\\}\\'"
                                    (cdr (assq 'sha256 descriptor))))
            (should (> (cdr (assq 'bytes descriptor)) (length text)))
            (should (= (cdr (assq 'bytes descriptor))
                       (length (encode-coding-string text 'utf-8-unix))))
            ;; A foreign Session, a tampered digest and a non-integer size are refused.
            (should-not (che-session-store-reference-valid-p
                         store (cons (cons 'sessionId "other-session")
                                     (cdr descriptor))))
            (should-not (che-session-store-reference-valid-p
                         store (cons (cons 'sha256 (make-string 64 ?a))
                                     (cdr descriptor))))
            (should-not (che-session-store-reference-valid-p
                         store (cons (cons 'bytes 1.5) (cdr descriptor))))
            ;; A reference whose producer was never queued is refused by name.
            (condition-case err
                (che-session-store-submit
                 store 'append-jsonl
                 (concat (json-encode (che-session--state-entry session)) "\n")
                 :references (vector stray))
              (error (setq failure (error-message-string err))))
            (should (equal "Session result reference before its payload producer"
                           failure))
            ;; A payload commit writes only its own result file: it carries no
            ;; journal revision and must not advance one.
            (che-test-store-wait (lambda () (zerop (che-session-store-pending store))))
            (should (zerop (che-session-store-committed-revision store)))
            (should-not (che-session-store-frozen-p store))
            ;; The committed payload resolves to the exact original characters.
            (che-session-store-resolve-results
             store "run-1" (vector nil descriptor)
             (lambda (value _handle) (setq resolved value)))
            (che-test-store-wait (lambda () resolved))
            (should (equal (vector nil text) resolved)))
        (che-test-store-close store))))))

(ert-deftest che-session-store-adoption-requires-a-validated-journal ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "adopt" 'gpt-4o))
           (id (che-session-id session))
           (root (file-name-as-directory che-session-directory))
           (file (che-session--file-name id))
           (context (list :run-id "run-7" :profile "profile-7"))
           (other (che-session-create "other" 'gpt-4o))
           (baseline (list :revision 7 :digest (make-string 64 ?a)
                           :bytes 1 :run-id "run-7" :profile "profile-7"))
           facts claimed writer store adopted outcome failure)
      (unwind-protect
          (progn
            ;; A store that neither adopted nor committed is not established,
            ;; and a well-shaped claim no committed journal can prove is
            ;; refused before any ownership claim.
            (let ((fresh (che-session-store-open "fresh-session" root)))
              (unwind-protect
                  (should-not (che-session-store-established-p fresh))
                (che-test-store-close fresh)))
            ;; The native admission is resolved by the owned reader: a journal that
            ;; is not there is a refusal, and no store is registered by it.
            (setq outcome (che-test-store-admit id root baseline))
            (should (eq 'refused (plist-get (cdr outcome) :status)))
            (should-not (car outcome))
            (setq failure nil)
            (condition-case err
                (che-test-store-admit id root (list :revision 7 :bytes 1
                                                    :digest "not-a-digest"
                                                    :run-id "run-7" :profile "profile-7"))
              (error (setq failure (error-message-string err))))
            (should (equal "Invalid Session admission expectation digest" failure))
            (setq failure nil)
            (condition-case err
                (che-test-store-admit id root (list :revision -1 :bytes 1
                                                    :digest (make-string 64 ?a)
                                                    :run-id "run-7" :profile "profile-7"))
              (error (setq failure (error-message-string err))))
            (should (equal "Invalid Session admission expectation revision" failure))
            (should-not (che-session-store-get root id))
            ;; A real ordered writer commits a real journal carrying context.
            (setq store (che-session-storage session))
            (dolist (submit (list (lambda ()
                                    (che-session-save-async session nil context))
                                  (lambda ()
                                    (che-session-save-state-async session nil context))))
              (let ((handle (funcall submit)))
                (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
                (should (che-session-store-handle-committed-p handle))))
            (che-test-store-close store)
            (setq store nil)
            (setq facts (che-test-store-journal-facts file))
            (should (= 2 (plist-get facts :revision)))
            (setq claimed (list :revision (plist-get facts :revision)
                                :digest (plist-get facts :digest)
                                :bytes (che-test-store-file-size file)
                                :run-id "run-7" :profile "profile-7"))
            ;; A forged digest, a stale revision and a mismatched context are each
            ;; a conflict the owned reader resolves, never an adoption.  A journal
            ;; that is missing, or that belongs to another Session, is a refusal.
            (dolist (case (list
                           (cons "captured expectation does not match the committed bytes"
                                 (plist-put (copy-sequence claimed) :digest (make-string 64 ?a)))
                           (cons "captured revision does not match the committed journal"
                                 (plist-put (copy-sequence claimed) :revision 3))
                           (cons "captured context does not match the committed journal"
                                 (plist-put (copy-sequence claimed) :run-id "run-8"))))
              (setq outcome (che-test-store-admit id root (cdr case)))
              (should (eq 'conflict (plist-get (cdr outcome) :status)))
              (should (equal (car case) (plist-get (cdr outcome) :reason)))
              (should-not (car outcome)))
            (setq failure nil)
            (setq outcome (che-test-store-admit (che-session-id other) root claimed))
            (should (eq 'refused (plist-get (cdr outcome) :status)))
            (should-not (car outcome))
            (should-not (che-session-store-get root id))
            ;; A live owner from another runtime is refused after validation.
            (setq writer (che-session-writer-open id root "runtime-foreign"))
            (unwind-protect
                (progn
                  (setq failure nil)
                  (condition-case err
                      (che-session-store-adopt-async id root claimed #'ignore)
                    (error (setq failure (error-message-string err))))
                  (should (equal "Session storage ownership is unavailable" failure)))
              (che-session-writer-close writer)
              (che-test-store-wait
               (lambda ()
                 (not (gethash (che-session-writer-key writer)
                               che-session-writer--owners)))))
            ;; A claim that agrees with the committed journal is adopted, and
            ;; the journal's own revision, digest and context continue the
            ;; write order.
            (setq outcome (che-test-store-admit id root claimed))
            (setq adopted (car outcome))
            ;; Only a complete, matched resolution installs the journal's own
            ;; revision and context, and it stays bound to the captured baseline.
            (should (eq 'complete (plist-get (cdr outcome) :status)))
            (should (eq 'captured-baseline (plist-get (cdr outcome) :verified-from)))
            (should (che-session-store-established-p adopted))
            (let ((committed (che-session-store-adopted-baseline adopted)))
              (should (= 2 (plist-get committed :revision)))
              (should (equal (plist-get facts :digest) (plist-get committed :digest)))
              (should (equal "run-7" (plist-get (plist-get committed :context) :run-id)))
              (should (equal "profile-7" (plist-get (plist-get committed :context) :profile)))
              ;; The admitted digest is the digest of exactly these bytes, so the
              ;; adopted baseline is bound to this journal and no other.
              (should (equal file (che-session-store-journal-path root id)))
              (should (equal (che-test-store-file-digest file)
                             (plist-get committed :digest))))
            (setq failure nil)
            (condition-case err
                (che-session-store-adopt-async id root claimed #'ignore)
              (error (setq failure (error-message-string err))))
            (should (equal "Session storage already has an owner in this runtime"
                           failure))
            ;; A journal mutation must record the revision it commits; a candidate
            ;; that records none is refused before it queues.
            (condition-case err
                (che-session-store-submit
                 adopted 'append-jsonl
                 (concat (json-encode (che-session--state-entry session)) "\n")
                 :base-revision 2)
              (error (setq failure (error-message-string err))))
            (should (equal "Session storage candidate does not record its journal revision"
                           failure))
            (should (= 2 (che-session-store-committed-revision adopted)))
            (should-not (che-session-store-pending-intents adopted))
            (let* ((staged (che-session--stamp-storage-revision
                            (che-session--state-entry session) 3))
                   (handle (che-session-store-submit
                            adopted 'append-jsonl
                            (concat (json-encode staged) "\n")
                            :base-revision 2
                            :sealed (list :entries (list staged))
                            :intent (list :kind 'append-jsonl :revision 3))))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle))
              (should (= 3 (che-session-store-committed-revision adopted)))
              (let ((after (che-test-store-journal-facts file)))
                (should (= 3 (plist-get after :revision)))
                (should (= 3 (plist-get after :states))))))
        (che-test-store-close adopted)
        (che-test-store-close store))))))

(ert-deftest che-session-store-committed-candidate-is-not-cancellable ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "committed" 'gpt-4o))
           (store (che-session-storage session))
           (view (che-session--stamped-view (che-session--logical-view session) 1))
           (content (che-session--view-bytes view)))
      (unwind-protect
          (let ((handle (che-session-store-submit
                         store 'replace-jsonl content
                         :sealed (list :view view)
                         :intent (list :kind 'replace-jsonl :revision 1))))
            (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
            (should (che-session-store-handle-committed-p handle))
            (should-error (che-session-store-cancel store handle))
            (should (= 1 (che-session-store-committed-revision store)))
            (should (equal content
                           (che-test-store-read
                            (che-session--file-name (che-session-id session))))))
        (che-test-store-close store))))))

(ert-deftest che-session-store-publication-adopts-the-sealed-candidate ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "sealed" 'gpt-4o))
           (file (che-session--file-name (che-session-id session)))
           (store (che-session-storage session))
           (sealed (make-che-message :id "m-sealed" :role :user :content "sealed"))
           (live (make-che-message :id "m-live" :role :user
                                   :content "mutated during the delay"))
           (name (che-session-name session))
           first seen)
      (unwind-protect
          (progn
            (let ((handle (che-session-save-async session)))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle))
              (should (= 1 (che-session-committed-revision session)))
              (should (equal (che-test-store-candidate-content session 1)
                             (che-test-store-read file))))
            (setq first (che-test-store-read file))
            ;; The staged mutation is the caller's live Session state.
            (che-session-add-message session sealed)
            (let* ((che-session-after-save-functions
                    (list (lambda (saved) (push saved seen))))
                   (expected (concat (json-encode (che-session--message-entry sealed)) "\n"
                                     (json-encode (che-session--stamp-storage-revision
                                                   (che-session--state-entry session) 2))
                                     "\n"))
                   (handle (che-session-commit-records session
                     (list (che-session--message-entry sealed)
                           (che-session--storage-state-entry session nil)))))
              ;; The staged candidate is pending intent, not committed state.
              (should-not (che-session-store-handle-done-p handle))
              (should (= 1 (che-session-committed-revision session)))
              (should (= 1 (length (che-session-pending-intents session))))
              (should (zerop (length (plist-get (che-session-committed-view session)
                                                :messages))))
              ;; The caller mutates the Session while the commit is in flight.
              (setf (che-session-name session) "mutated during the delay")
              (setf (che-session-messages session)
                    (append (che-session-messages session) (list live)))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle))
              (should (= 2 (che-session-committed-revision session)))
              (should-not (che-session-pending-intents session))
              ;; The committed view and the committed bytes are the sealed
              ;; candidate, not the mutation made during the delay.
              (let ((view (che-session-committed-view session)))
                (should (= 1 (length (plist-get view :messages))))
                (should (equal (che-session--message-entry sealed)
                               (car (plist-get view :messages))))
                (should (equal name (che-test-store-field (plist-get view :state) 'name))))
              (let* ((lines (split-string (substring (che-test-store-read file) (length first)) "\n" t))
                     (old-lines (split-string first "\n" t))
                     (old-state (json-parse-string (cadr old-lines) :object-type 'hash-table :null-object nil :false-object :json-false))
                     (message (json-parse-string (car lines) :object-type 'hash-table :null-object nil :false-object :json-false))
                     (delta (json-parse-string (cadr lines) :object-type 'hash-table :null-object nil :false-object :json-false))
                     (state (che-session--expand-state-delta delta old-state)))
                (should (= (length lines) 2))
                (should (equal (gethash "type" delta) "state-delta"))
                (should (equal expected (concat (json-encode message) "\n"
                                                (json-encode state) "\n"))))
              (should-not (string-match-p "mutated during the delay"
                                          (che-test-store-read file)))
              ;; The after-save observers were shown the committed view, not
              ;; the live Session object the caller kept mutating.
              (should (= 1 (length seen)))
              (should-not (eq session (car seen)))
              (should (equal name (che-session-name (car seen))))
              (should (= 1 (length (che-session-messages (car seen)))))
              (should (equal (che-session--message-entry sealed)
                             (che-session--message-entry
                              (car (che-session-messages (car seen))))))))
        (che-test-store-close store))))))

(ert-deftest che-session-store-stale-candidate-baseline-is-refused ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "stale" 'gpt-4o))
           (store (che-session-storage session))
           (base (che-session-store-base-revision store))
           (view (che-session--stamped-view (che-session--logical-view session) 1))
           (content (che-session--view-bytes view))
           (records (concat (json-encode (che-session--stamp-storage-revision
                                          (che-session--state-entry session) 1))
                            "\n"))
           failure)
      (unwind-protect
          (progn
            (should (= 0 base))
            (che-session-store-submit store 'replace-jsonl
                                      content
                                      :base-revision base
                                      :sealed (list :view view)
                                      :intent (list :kind 'replace-jsonl :revision 1))
            (should (= 1 (che-session-store-pending store)))
            (should (= 1 (length (che-session-store-pending-intents store))))
            ;; A second candidate claiming the same chain head would publish
            ;; content derived from a superseded revision.
            (condition-case err
                (che-session-store-submit store 'append-jsonl records
                                          :base-revision base)
              (error (setq failure (error-message-string err))))
            (should (equal "Session storage baseline is stale" failure))
            (should (= 1 (che-session-store-pending store)))
            (should (= 1 (length (che-session-store-pending-intents store)))))
        (che-test-store-close store))))))

(ert-deftest che-session-store-commit-acknowledgement-must-match-the-seal ()
  ;; The worker's commit acknowledgement is injected here because no public
  ;; entry point may supply one; a foreign acknowledgement must never publish.
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "ack" 'gpt-4o))
           (store (che-session-storage session))
           (content (che-session--journal-content session))
           (published nil)
           (handle (che-session-store--handle-create
                    :id "candidate-ack" :session-id (che-session-id session)
                    :kind 'replace-jsonl :status 'queued))
           (candidate (che-session-store--candidate-create
                       :id "candidate-ack" :kind 'replace-jsonl :revision 1
                       :base-revision 0
                       :digest (secure-hash 'sha256
                                            (encode-coding-string content 'utf-8-unix))
                       :publish (lambda (_value _handle) (setq published t))
                       :status 'queued)))
      (unwind-protect
          (progn
            (setf (che-session-store-candidate-handle candidate) handle)
            (setf (che-session-store-candidates store) (list candidate))
            (che-session-store--settle store candidate 'committed
                                       ;; The worker reports this shape.
                                       (list (cons 'sha256 (make-string 64 ?c))))
            (should (eq 'indeterminate (che-session-store-handle-status handle)))
            (should (equal "commit acknowledgement does not match the sealed candidate"
                           (che-session-store-handle-reason handle)))
            (should-not (che-session-store-handle-committed-p handle))
            (should (che-session-store-frozen-p store))
            (should-not published)
            (should-not (che-session-store-accepting-p store))
            (should-not (che-session-committed-revision session))
            (should (zerop (che-session-store-committed-revision store))))
        (che-session-store-close store))))))

(ert-deftest che-session-store-in-place-mutations-preserve-committed-candidate ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create (copy-sequence "sealed") 'gpt-4o))
           (message (make-che-message :id "mutable-message" :role :user
                                     :content (copy-sequence "payload")))
           (nested (vector (copy-sequence "nested")))
           store observed)
      (setf (che-session-messages session) (list message)
            (che-session-metadata session) (list (cons 'nested nested)))
      (setq store (che-session-storage session))
      (unwind-protect
          (let* ((che-session-after-save-functions
                  (list (lambda (saved) (setq observed saved))))
                 (handle (che-session-save-async session))
                 (expected (che-test-store-candidate-content session 1)))
            (should-not (che-session-store-handle-done-p handle))
            (aset (che-session-name session) 0 ?X)
            (aset (che-message-content message) 0 ?X)
            (aset (aref nested 0) 0 ?X)
            (aset nested 0 "replaced")
            (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
            (should (che-session-store-handle-committed-p handle))
            (should observed)
            (should (equal expected (che-test-store-read (che-session-history-file session))))
            (should (equal "sealed" (che-session-name observed)))
            (should (equal "payload" (che-message-content
                                      (car (che-session-messages observed)))))
            (should (equal ["nested"] (cdr (assq 'nested (che-session-metadata observed))))))
        (che-test-store-close store))))))

(ert-deftest che-session-store-read-projections-cannot-mutate-authority ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create (copy-sequence "sealed") 'gpt-4o))
           (store (che-session-storage session)) observed)
      (unwind-protect
          (let* ((che-session-after-save-functions
                  (list (lambda (saved) (setq observed saved))))
                 (handle (che-session-save-async session)))
            (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
            (should (che-session-store-handle-committed-p handle))
            (let* ((view (che-session-committed-view session))
                   (name (cdr (assq 'name (plist-get view :state)))))
              (aset name 0 ?X)
              (aset (cdr (assq 'id (plist-get view :header))) 0 ?Z))
            (aset (che-session-name observed) 0 ?Y)
            (let ((again (che-session-committed-view session)))
              (should (equal "sealed" (cdr (assq 'name (plist-get again :state)))))
              (should (equal (che-session-id session)
                             (cdr (assq 'id (plist-get again :header)))))
              (should-not (assq 'name (plist-get again :header)))))
        (che-test-store-close store))))))

(ert-deftest che-session-store-mixed-kind-commits-advance-only-journal-mutations ()
  "Payload and read commits must leave the committed journal alone."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "mixed" 'gpt-4o))
           (file (che-session--file-name (che-session-id session)))
           (message (make-che-message :id "m-mixed" :role :user :content "hi"))
           (store (che-session-storage session))
           descriptor before)
      (unwind-protect
          (progn
            (let ((handle (che-session-save-async session)))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle)))
            (should (= 1 (che-session-store-committed-revision store)))
            (setq before (che-test-store-journal-facts file))
            (should (= 1 (plist-get before :revision)))
            (should (= 1 (plist-get before :states)))
            (setq descriptor (che-session-store-admit-result store "run-mixed" "结果"))
            (should (che-session-store-reference-valid-p store descriptor))
            (che-test-store-wait (lambda () (zerop (che-session-store-pending store))))
            (let (resolved)
              (che-session-store-resolve-results
               store "run-mixed" (vector nil descriptor)
               (lambda (value _handle) (setq resolved value)))
              (che-test-store-wait (lambda () resolved))
              (should (equal (vector nil "结果") resolved)))
            ;; Both jobs committed, and neither one touched the journal.
            (should (= 1 (che-session-store-committed-revision store)))
            (should-not (che-session-store-frozen-p store))
            (let ((after (che-test-store-journal-facts file)))
              (should (= 1 (plist-get after :revision)))
              (should (= 1 (plist-get after :states)))
              (should (equal (plist-get before :digest) (plist-get after :digest))))
            ;; The next journal mutation still claims the successor revision.
            (che-session-add-message session message)
            (let ((handle (che-session-commit-records session
                           (list (che-session--message-entry message)
                                 (che-session--storage-state-entry session nil)))))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle)))
            (should (= 2 (che-session-store-committed-revision store)))
            (let ((after (che-test-store-journal-facts file)))
              (should (= 2 (plist-get after :revision)))
              (should (= 2 (plist-get after :states)))))
        (che-test-store-close store))))))

(ert-deftest che-session-store-replace-reopen-continues-the-recorded-revision ()
  "A cold reopen must continue the revision the committed bytes record."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "reopen" 'gpt-4o))
           (id (che-session-id session))
           (file (che-session--file-name id))
           (root (file-name-as-directory che-session-directory))
           (store (che-session-storage session))
           facts claimed adopted outcome)
      (unwind-protect
          (progn
            (let ((handle (che-session-save-async session nil '(:run-id "run-reopen"))))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle)))
            (setq facts (che-test-store-journal-facts file))
            (should (= 1 (plist-get facts :revision)))
            (che-test-store-close store)
            (setq store nil)
            ;; A freshly opened store has no commit history to continue from.
            (let ((fresh (che-session-store-open (copy-sequence id) root)))
              (unwind-protect
                  (should-not (che-session-store-established-p fresh))
                (che-test-store-close fresh)))
            (setq claimed (list :revision (plist-get facts :revision)
                                :digest (plist-get facts :digest)
                                :bytes (che-test-store-file-size file)
                                :run-id "run-reopen" :profile nil))
            (setq outcome (che-test-store-admit id root claimed)
                  adopted (car outcome))
            (should (eq 'complete (plist-get (cdr outcome) :status)))
            (should (= 1 (che-session-store-committed-revision adopted)))
            (let* ((view (che-session--stamped-view
                          (che-session--logical-view session '(:run-id "run-reopen")) 2))
                   (handle (che-session-store-submit
                            adopted 'replace-jsonl
                            (che-session--view-bytes view)
                            :base-revision 1
                            :sealed (list :view view)
                            :intent (list :kind 'replace-jsonl :revision 2))))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle)))
            (should (= 2 (che-session-store-committed-revision adopted)))
            (let ((after (che-test-store-journal-facts file)))
              (should (= 2 (plist-get after :revision)))
              (should (= 1 (plist-get after :states))))
            (che-test-store-close adopted)
            (setq adopted nil)
            ;; A spliced state record breaks the recorded chain, so the journal is
            ;; refused rather than adopted with an inferred revision.
            (che-test-store-write-journal
             file (list (che-test-store-header-record id)
                        (che-test-store-state-record 4 "run-4")
                        (che-test-store-state-record 4 "run-4")))
            (setq outcome (che-test-store-admit id root claimed))
            (should-not (car outcome))
            (should (eq 'refused (plist-get (cdr outcome) :status)))
            (should (equal "journal revision chain is not strictly increasing"
                           (plist-get (cdr outcome) :reason))))
        (che-test-store-close adopted)
        (che-test-store-close store))))))

(ert-deftest che-session-store-adoption-reads-the-recorded-revision-not-a-count ()
  "Two state records recording 5 then 6 adopt as revision 6, never as 2."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((root (file-name-as-directory che-session-directory))
           (id "recorded-one")
           (file (che-session-store-journal-path root id))
           (recorded (list (che-test-store-header-record id)
                           (che-test-store-state-record 5 "run-5")
                           (che-test-store-state-record 6 "run-6")
                           (che-session--message-entry
                            (make-che-message :id "m-1" :role :user :content "data"
                                              :timestamp '(27000 1 0 0)))))
           (counted (list (che-test-store-header-record id)
                          (che-test-store-state-record 6 "run-6")
                          (che-test-store-state-record 5 "run-5")))
           (plain (list (che-test-store-header-record id)
                        (che-test-store-state-record nil)))
           claimed adopted outcome)
      (unwind-protect
          (progn
            (che-test-store-write-journal file recorded)
            (setq claimed (list :revision 6
                                :digest (che-test-store-file-digest file)
                                :bytes (che-test-store-file-size file)
                                :run-id "run-6" :profile nil))
            (setq outcome (che-test-store-admit id root claimed)
                  adopted (car outcome))
            (should (eq 'complete (plist-get (cdr outcome) :status)))
            (should (che-session-store-established-p adopted))
            (should (= 6 (che-session-store-committed-revision adopted)))
            (should (= 6 (plist-get (che-session-store-adopted-baseline adopted)
                                    :revision)))
            (che-test-store-close adopted)
            (setq adopted nil)
            ;; The state count is 2 here, and a claim of 2 must be refused.
            (setq outcome (che-test-store-admit
                           id root (plist-put (copy-sequence claimed) :revision 2)))
            (should-not (car outcome))
            (should (eq 'conflict (plist-get (cdr outcome) :status)))
            (should (equal "captured revision does not match the committed journal"
                           (plist-get (cdr outcome) :reason)))
            (che-test-store-write-journal file counted)
            (setq outcome (che-test-store-admit id root claimed))
            (should-not (car outcome))
            (should (eq 'refused (plist-get (cdr outcome) :status)))
            (should (equal "journal revision chain is not strictly increasing"
                           (plist-get (cdr outcome) :reason)))
            (che-test-store-write-journal file plain)
            (setq outcome (che-test-store-admit id root claimed))
            (should-not (car outcome))
            (should (eq 'refused (plist-get (cdr outcome) :status)))
            (should (equal "journal predates the durable revision contract"
                           (plist-get (cdr outcome) :reason))))
        (che-test-store-close adopted))))))

;;; test-che-session-store.el ends here

(ert-deftest che-session-publication-check-delays-successors-and-effects ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "publication check" 'default))
           (store (che-session-storage session)) resolve first second published continued)
      (unwind-protect
          (progn
            (setq first (che-test-store-submit-replace
                         session store :publication-check
                         (lambda (_value _handle done) (setq resolve done) nil)
                         :publish (lambda (&rest _) (push 'first published))
                         :continuation (lambda (&rest _) (push 'first continued))))
            (setq second (che-test-store-submit-replace
                          session store :publish (lambda (&rest _) (push 'second published))
                          :continuation (lambda (&rest _) (push 'second continued))))
            (che-test-store-wait (lambda () (and resolve (che-session-store-settlements store))))
            (should-not (che-session-store-handle-done-p first))
            (should-not (che-session-store-handle-done-p second))
            (should-not published) (should-not continued)
            (should (file-exists-p (che-session-history-file session)))
            (funcall resolve 'verified)
            (funcall resolve 'refused)
            (che-test-store-wait (lambda () (che-session-store-handle-done-p second)))
            (should (equal '(second first) published))
            (should (equal '(second first) continued))
            (should (= 2 (che-session-store-committed-revision store))))
        (che-test-store-close store))))))

(ert-deftest che-session-publication-check-new-ack-waits-for-scheduled-drain ()
  "A real successor ACK cannot overtake an earlier retained publication."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "ACK drain race" 'default))
           (store (che-session-storage session))
           (settle (symbol-function 'che-session-store--settle))
           resolve-first resolve-second first second third captured order)
      (unwind-protect
          (cl-letf (((symbol-function 'che-session-store--settle)
                     (lambda (owner candidate status value &rest options)
                       (if (and (not captured) (eq owner store) (eq status 'committed)
                                (eq third (che-session-store-candidate-handle candidate)))
                           (setq captured (list candidate status value))
                         (apply settle owner candidate status value options)))))
            (setq first
                  (che-test-store-submit-replace
                   session store :publication-check
                   (lambda (_value _handle done) (setq resolve-first done) nil)
                   :continuation (lambda (&rest _) (push 'first order))))
            (setq second
                  (che-test-store-submit-replace
                   session store :publication-check
                   (lambda (_value _handle done) (setq resolve-second done) nil)
                   :continuation (lambda (&rest _) (push 'second order))))
            (setq third
                  (che-session-store-submit
                   store 'put-result "{\"response\":\"unexecuted\"}" :run-id "run-ack"
                   :continuation (lambda (&rest _) (push 'third order))))
            (che-test-store-wait
             (lambda () (and resolve-first captured (che-session-store-settlements store))))
            (funcall resolve-first 'verified)
            (should (che-session-store-drain-timer store))
            ;; Deliver the worker's real result ACK before the drain timer runs.
            (apply settle store captured)
            (apply settle store captured)
            (should-not (che-session-store-frozen-p store))
            (should (equal '(first) order))
            (should-not (che-session-store-handle-done-p second))
            (should-not (che-session-store-handle-done-p third))
            (che-test-store-wait (lambda () resolve-second))
            (should-not (che-session-store-handle-done-p third))
            (funcall resolve-second 'verified)
            (che-test-store-wait (lambda () (che-session-store-handle-done-p third)))
            (should (equal '(third second first) order))
            (dolist (handle (list first second third))
              (should (che-session-store-handle-published-p handle))))
        (che-test-store-close store))))))

(ert-deftest che-session-store-unretained-ack-overtake-still-refuses ()
  "Queueing valid retained ACKs never authorizes an actual predecessor overtake."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "foreign ACK order" 'default))
           (store (che-session-storage session))
           (digest (make-string 64 ?a))
           (first (che-session-store--candidate-create :id "first" :kind 'put-result
                   :status 'queued :digest digest))
           (second (che-session-store--candidate-create :id "second" :kind 'put-result
                    :status 'queued :digest digest)) continued)
      (unwind-protect
          (progn
            (dolist (candidate (list first second))
              (setf (che-session-store-candidate-handle candidate)
                    (che-session-store--handle-create
                     :id (che-session-store-candidate-id candidate)
                     :session-id (che-session-id session) :kind 'put-result :status 'queued)
                    (che-session-store-candidate-continuation candidate)
                    (lambda (&rest _) (setq continued t))))
            (setf (che-session-store-candidates store) (list first second))
            (che-session-store--settle store second 'committed `((sha256 . ,digest)))
            (should (eq 'indeterminate
                        (che-session-store-handle-status
                         (che-session-store-candidate-handle second))))
            (should (equal "commit overtook an unsettled predecessor"
                           (che-session-store-handle-reason
                            (che-session-store-candidate-handle second))))
            (should (che-session-store-frozen-p store))
            (should-not continued))
        (che-test-store-close store))))))

(ert-deftest che-session-publication-check-close-fences-late-success ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "close publication" 'default))
           (store (che-session-storage session)) resolve handle published continued)
      (unwind-protect
          (progn
            (setq handle (che-test-store-submit-replace
                          session store :publication-check
                          (lambda (_value _handle done) (setq resolve done) nil)
                          :publish (lambda (&rest _) (setq published t))
                          :continuation (lambda (&rest _) (setq continued t))))
            (che-test-store-wait (lambda () resolve))
            (che-test-store-close store)
            (funcall resolve 'verified)
            (should (che-session-store-handle-done-p handle))
            (should (che-session-store-frozen-p store))
            (should-not published) (should-not continued)
            (should-not (che-session-store-publication store)))
        (che-test-store-close store))))))

(ert-deftest che-session-publication-check-timeout-fences-effects ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session-store-publication-timeout 0.02)
           (session (che-session-create "timeout publication" 'default))
           (store (che-session-storage session)) resolve handle published)
      (unwind-protect
          (progn
            (setq handle (che-test-store-submit-replace
                          session store :publication-check
                          (lambda (_value _handle done) (setq resolve done) nil)
                          :publish (lambda (&rest _) (setq published t))))
            (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
            (should resolve) (should-not published)
            (should (che-session-store-frozen-p store))
            (funcall resolve 'verified)
            (should-not published)
            (should-not (che-session-store-publication-timer store)))
        (che-test-store-close store))))))

(ert-deftest che-session-publication-check-cancel-retains-ack-without-cancelling-writer ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "cancel publication" 'default))
           (store (che-session-storage session)) resolve handle continued)
      (unwind-protect
          (progn
            (setq handle (che-test-store-submit-replace
                          session store :publication-check
                          (lambda (_value _handle done) (setq resolve done) nil)
                          :continuation (lambda (&rest _) (setq continued t))))
            (che-test-store-wait (lambda () resolve))
            (should (= 1 (che-session-store-handle-revision handle)))
            (should (= 1 (che-session-store-committed-revision store)))
            (should (= 1 (length (che-session-store-committed-ledger store))))
            (cl-letf (((symbol-function 'che-session-writer-cancel)
                       (lambda (&rest _) (ert-fail "must not cancel an acknowledged writer job"))))
              (che-session-store-cancel store handle))
            (funcall resolve 'verified)
            (should (che-session-store-handle-committed-p handle))
            (should-not (che-session-store-handle-published-p handle))
            (should-not continued)
            (should (che-session-store-frozen-p store)))
        (che-test-store-close store))))))

(ert-deftest che-session-publication-check-deadline-refuses-before-timer-delivery ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "deadline publication" 'default))
           (store (che-session-storage session)) resolve handle published)
      (unwind-protect
          (progn
            (setq handle (che-test-store-submit-replace
                          session store :publication-check
                          (lambda (_value _handle done) (setq resolve done) nil)
                          :publish (lambda (&rest _) (setq published t))))
            (che-test-store-wait (lambda () resolve))
            (let ((expired (1+ (che-session-store-publication-deadline store))))
              (cl-letf (((symbol-function 'float-time) (lambda (&rest _) expired)))
                (funcall resolve 'verified)))
            (should (che-session-store-handle-done-p handle))
            (should-not published)
            (should (che-session-store-frozen-p store)))
        (che-test-store-close store))))))

(ert-deftest che-session-publication-check-refuses-new-preparation-while-pending ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "pending publication" 'default))
           (store (che-session-storage session)) resolve handle)
      (unwind-protect
          (progn
            (setq handle (che-test-store-submit-replace
                          session store :publication-check
                          (lambda (_value _handle done) (setq resolve done) nil)))
            (che-test-store-wait (lambda () resolve))
            (should (plist-get (che-session-store-inspect store) :publication-pending))
            (should-not (che-session-store-accepting-p store))
            (should (= 1 (che-session-store-pending store)))
            (let ((clones 0))
              (cl-letf (((symbol-function 'che-session--detached-session)
                         (lambda (&rest _) (cl-incf clones) (error "history cloned"))))
                (let ((failure (should-error (che-model-selection-prepare
                                              session (che-model-selection-target 'deepseek)))))
                  (should (string-match-p "publication verification"
                                          (error-message-string failure)))))
              (should (zerop clones)))
            (should-error (che-test-store-submit-replace session store))
            (funcall resolve 'verified)
            (should (che-session-store-handle-published-p handle)))
        (che-test-store-close store))))))

(ert-deftest che-session-publication-check-close-cleans-owned-verifier-once ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "cleanup publication" 'default))
           (store (che-session-storage session)) resolve handle timer (cleanups 0))
      (unwind-protect
          (progn
            (setq handle (che-test-store-submit-replace
                          session store :publication-check
                          (lambda (_value _handle done)
                            (setq resolve done timer (run-at-time 10 nil #'ignore))
                            (lambda () (cl-incf cleanups) (cancel-timer timer)))))
            (che-test-store-wait (lambda () resolve))
            (che-test-store-close store)
            (funcall resolve 'verified)
            (funcall resolve 'verified)
            (should (= cleanups 1))
            (should-not (memq timer timer-list))
            (should (che-session-store-handle-done-p handle))
            (should-not (che-session-store-handle-published-p handle)))
        (when timer (cancel-timer timer))
        (che-test-store-close store))))))

(ert-deftest che-session-publication-check-inline-completion-registers-cleanup-first ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "inline publication" 'default))
           (store (che-session-storage session)) handle order)
      (unwind-protect
          (progn
            (setq handle (che-test-store-submit-replace
                          session store :publication-check
                          (lambda (_value _handle done)
                            (funcall done 'verified)
                            (push 'returned order)
                            (lambda () (push 'cleanup order)))
                          :publish (lambda (&rest _) (push 'published order))
                          :continuation (lambda (&rest _) (push 'continued order))))
            (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
            (should (equal '(continued published cleanup returned) order))
            (should (che-session-store-handle-published-p handle)))
        (che-test-store-close store))))))

(ert-deftest che-session-publication-check-drain-scheduling-failure-freezes-successor ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "drain publication" 'default))
           (store (che-session-storage session)) resolve first second continued)
      (unwind-protect
          (progn
            (setq first (che-test-store-submit-replace
                         session store :publication-check
                         (lambda (_value _handle done) (setq resolve done) nil)))
            (setq second (che-test-store-submit-replace
                          session store :continuation (lambda (&rest _) (setq continued t))))
            (che-test-store-wait (lambda () (and resolve (che-session-store-settlements store))))
            (cl-letf (((symbol-function 'run-at-time)
                       (lambda (&rest _) (error "owned scheduling failure"))))
              (funcall resolve 'verified))
            (should (che-session-store-handle-published-p first))
            (should (eq 'indeterminate (che-session-store-handle-status second)))
            (should (che-session-store-frozen-p store))
            (should-not continued))
        (che-test-store-close store))))))

(ert-deftest che-session-publication-check-close-retains-deferred-physical-ack ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "close ACKs" 'default))
           (store (che-session-storage session)) resolve first second published)
      (unwind-protect
          (progn
            (setq first (che-test-store-submit-replace
                         session store :publication-check
                         (lambda (_value _handle done) (setq resolve done) nil)
                         :publish (lambda (&rest _) (setq published t))))
            (setq second (che-test-store-submit-replace session store))
            (che-test-store-wait (lambda () (and resolve (che-session-store-settlements store))))
            (should (= 2 (plist-get (che-test-store-journal-facts
                                    (che-session-history-file session)) :revision)))
            (che-test-store-close store)
            (funcall resolve 'verified)
            (should (che-session-store-handle-committed-p first))
            (should-not (che-session-store-handle-published-p first))
            (should (eq 'indeterminate (che-session-store-handle-status second)))
            (should-not published)
            (should-not (che-session-store-drain-timer store))
            (should-not (che-session-store-publication-timer store))
            (should-not (che-session-store-settlements store)))
        (che-test-store-close store))))))

(ert-deftest che-session-store-comparison-composition-preserves-order-and-inputs ()
  "Repeated header/state replacements and message additions retain wire order."
  (let* ((history '(((type . "message") (id . "old") (content . "中😀"))))
         (view (list :header '((type . "header") (id . "initial"))
                     :state '((type . "state") (name . "initial")) :messages history))
         (entries '(((type . "state") (name . "first"))
                    ((type . "message") (id . "a"))
                    ((type . "header") (id . "replacement"))
                    ((type . "message") (id . "b"))
                    ((type . "state") (name . "last"))))
         (original-view (che-session--view-bytes view))
         (original-entries (che-session--entries-bytes entries))
         (composed (che-session--view-compose view entries)))
    (should (equal (che-session--view-bytes composed)
                   (che-session--entries-bytes
                    '(((type . "header") (id . "replacement"))
                      ((type . "state") (name . "last"))
                      ((type . "message") (id . "old") (content . "中😀"))
                      ((type . "message") (id . "a"))
                      ((type . "message") (id . "b"))))))
    (should (equal original-view (che-session--view-bytes view)))
    (should (equal original-entries (che-session--entries-bytes entries)))
    ;; The temporary outer/spine can be consumed without editing its inputs.
    (setcar (plist-get composed :messages) '((type . "message") (id . "temporary")))
    (should (equal original-view (che-session--view-bytes view)))))

(ert-deftest che-session-store-bulk-comparison-keeps-observer-data-detached ()
  "Borrowing comparison bodies never leaks them through committed observers."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "bulk comparison" 'kimi))
           (store (che-session-storage session))
           (initial (cl-loop for n below 32 collect
                             (make-che-message :id (format "old-%d" n) :role :user
                                               :content (make-string 4096 ?o)
                                               :timestamp '(27000 0 0 0))))
           (added (cl-loop for n below 256 collect
                           (make-che-message :id (format "added-%d" n) :role :assistant
                                             :content (make-string 2048 ?a)
                                             :timestamp '(27000 1 0 0))))
           seen)
      (unwind-protect
          (progn
            (let ((first (che-session-append-messages-async session initial)))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p first)))
              (should (che-session-store-handle-published-p first)))
            (let* ((che-session-after-save-functions
                    (list (lambda (observer)
                            (setq seen observer)
                            (aset (che-message-content (car (che-session-messages observer))) 0 ?X))))
                   (handle (che-session-append-messages-async session added)))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-published-p handle))
              (should (= 288 (length (che-session-messages seen))))
              (should (= ?o (aref (che-message-content (car (che-session-messages session))) 0)))
              (let ((committed (che-session-committed-view session)))
                (should (= 288 (length (plist-get committed :messages))))
                (should (= ?o (aref (alist-get 'content (car (plist-get committed :messages))) 0)))
                (should (equal (mapcar (lambda (record) (alist-get 'id record))
                                      (plist-get committed :messages))
                               (append (mapcar #'che-message-id initial)
                                       (mapcar #'che-message-id added)))))))
        (che-test-store-close store))))))

(ert-deftest che-session-store-copy-long-spine-preserves-isolation ()
  "History length must not consume Lisp evaluation depth."
  (let* ((max-lisp-eval-depth 800)
         (table (make-hash-table :test 'equal))
         (tail (copy-sequence "tail"))
         (source (cl-loop for n below 2048 collect
                          (vector (copy-sequence "message") n)))
         copy)
    (puthash (copy-sequence "key") (vector (copy-sequence "value")) table)
    (setcdr (last source) (cons table tail))
    (setq copy (che-session-store--copy-detached source))
    (let ((original source) (detached copy))
      (dotimes (index 2048)
        (should (equal (car original) (car detached)))
        (should (= index (aref (car detached) 1)))
        (should-not (eq original detached))
        (should-not (eq (car original) (car detached)))
        (should-not (eq (aref (car original) 0) (aref (car detached) 0)))
        (setq original (cdr original) detached (cdr detached))))
    (aset (aref (car source) 0) 0 ?X)
    (aset (aref (gethash "key" table) 0) 0 ?X)
    (aset tail 0 ?X)
    (should (equal (aref (car copy) 0) "message"))
    (let ((last (nthcdr 2048 copy)))
      (should (equal (aref (gethash "key" (car last)) 0) "value"))
      (should (equal (cdr last) "tail")))))

(ert-deftest che-session-store-copy-cyclic-spine-refuses ()
  "Malformed cyclic history must not turn iterative copying into a UI hang."
  (dolist (length '(1 2 7))
    (let ((source (make-list length "value")))
      (setcdr (last source) source)
      (should-error (che-session-store--copy-detached source)
                    :type 'error))))

(ert-deftest che-agent-completed-result-waits-for-owned-publication ()
  "A real held writer verification must not fail or replay a completed result."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "result wait" 'kimi-code))
           (store (che-session-storage session))
           (run (che-agent--run-create :session session :run-id "result-wait"
                                      :step 1 :provider 'kimi-code :model "k3-256k"))
           (payload (list :result (list :content "captured answer")))
           resolve accepted failures (requests 0) handle)
      (unwind-protect
          (cl-letf (((symbol-function 'che-agent--handle-result)
                     (lambda (_run result) (push (plist-get result :content) accepted)))
                    ((symbol-function 'che-agent--emit) #'ignore)
                    ((symbol-function 'che-agent--finish)
                     (lambda (_run &rest reason) (push reason failures)))
                    ((symbol-function 'che-llm-request-async)
                     (lambda (&rest _) (cl-incf requests) (error "Model replay"))))
            (setq handle (che-test-store-submit-replace
                          session store :publication-check
                          (lambda (_value _handle done) (setq resolve done) nil)))
            (che-test-store-wait (lambda () resolve))
            (che-agent--accept-completed-model-result run nil nil nil payload "request-1")
            (should-not failures)
            (should-not accepted)
            (setf (plist-get (plist-get payload :result) :content) "mutated caller")
            (funcall resolve 'verified)
            (che-test-store-wait (lambda () accepted))
            (should (equal accepted '("captured answer")))
            (should (che-session-store-handle-published-p handle))
            (should-not failures)
            (should (zerop requests)))
        (che-test-store-close store))))))

(ert-deftest che-agent-completed-result-wait-respects-terminal-fence ()
  "A stopped Run cannot parse the result when its predecessor finally publishes."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "result fence" 'kimi-code))
           (store (che-session-storage session))
           (run (che-agent--run-create :session session :run-id "result-fence"
                                      :step 1 :provider 'kimi-code :model "k3-256k"))
           resolve accepted failures)
      (unwind-protect
          (cl-letf (((symbol-function 'che-agent--handle-result)
                     (lambda (&rest _) (setq accepted t)))
                    ((symbol-function 'che-agent--emit) #'ignore)
                    ((symbol-function 'che-agent--finish)
                     (lambda (&rest _) (setq failures t))))
            (che-test-store-submit-replace
             session store :publication-check
             (lambda (_value _handle done) (setq resolve done) nil))
            (che-test-store-wait (lambda () resolve))
            (che-agent--accept-completed-model-result
             run nil nil nil '(:result (:content "late answer")) "request-fence")
            (should-not failures)
            (setf (che-agent-run-state-status run) 'closing
                  (che-agent-run-state-cancelled run) t)
            (funcall resolve 'verified)
            (should-not accepted)
            (should-not failures)
            (should-not (che-agent-run-state-pending-controls run)))
        (che-test-store-close store))))))


(ert-deftest che-agent-completed-result-wait-discards-changed-step ()
  "A held result from another step never parses in the current step."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "result fence" 'kimi-code))
           (store (che-session-storage session))
           (run (che-agent--run-create :session session :run-id "result-fence"
                                      :step 1 :provider 'kimi-code :model "k3-256k"))
           resolve accepted failures)
      (unwind-protect
          (cl-letf (((symbol-function 'che-agent--handle-result)
                     (lambda (&rest _) (setq accepted t)))
                    ((symbol-function 'che-agent--emit) #'ignore)
                    ((symbol-function 'che-agent--finish)
                     (lambda (&rest _) (setq failures t))))
            (che-test-store-submit-replace
             session store :publication-check
             (lambda (_value _handle done) (setq resolve done) nil))
            (che-test-store-wait (lambda () resolve))
            (che-agent--accept-completed-model-result
             run nil nil nil '(:result (:content "late answer")) "request-fence")
            (should-not failures)
            (setf (che-agent-run-state-step run) 2)
            (funcall resolve 'verified)
            (should-not accepted)
            (should-not failures)
            (should-not (che-agent-run-state-pending-controls run)))
        (che-test-store-close store))))))

(ert-deftest che-agent-task-marker-follows-owned-predecessor ()
  "A queued predecessor and a new foreground Task publish without live drift."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-task--registry (make-hash-table :test 'equal))
           (che-task--loaded-p t) (che-task-auto-save nil)
           (session (che-session-create "Task marker" 'kimi-code))
           (store (che-session-storage session))
           started run failures)
      (unwind-protect
          (cl-letf (((symbol-function 'che-agent--turn)
                     (lambda (_run) (setq started t))))
            (che-session-metadata-set session 'activeTaskId "previous-failed-task")
            (let ((initial (che-session-save-async session)))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p initial)))
              (should (che-session-store-handle-published-p initial)))
            ;; This is the same ordered predecessor boundary as a restored
            ;; summary's identity refresh, without reading external projects.
            (che-session-set-metadata-async session 'fixtureRefresh "refreshed")
            (setq run (che-agent-start
                       (list :session session :provider 'kimi-code :model "k3-256k"
                             :track-task t :task-id "next-owned-task"
                             :on-event (lambda (event)
                                         (when (eq (plist-get event :type) 'agent-end)
                                           (push event failures))))))
            (che-test-store-wait (lambda () (or started failures)))
            (should-not failures)
            (should started)
            (should-not (che-session-store-frozen-p store))
            (should (equal (che-session-metadata-get session 'activeTaskId)
                           "next-owned-task")))
        (when run
          (che-run-intervention-unregister-runtime
           session (che-agent-run-state-run-id run) run))
        (che-test-store-close store))))))

(ert-deftest che-agent-frozen-task-marker-keeps-committed-owner ()
  "Frozen closeout must neither reopen the writer nor mutate its Task marker."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "frozen marker" 'kimi-code))
           (store (che-session-storage session)))
      (unwind-protect
          (progn
            (che-session-metadata-set session 'activeTaskId "owned-task")
            (let ((handle (che-session-save-async session)))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-published-p handle)))
            (che-session-store--freeze store "fixture publication refusal")
            (che-agent--set-active-task-id session nil)
            (should (che-session-store-frozen-p store))
            (should (equal (che-session-metadata-get session 'activeTaskId) "owned-task"))
            (should (zerop (che-session-store-pending store))))
        (che-test-store-close store))))))

(ert-deftest che-agent-frozen-closeout-still-delivers-native-end ()
  "A tracked failed Task reaches its caller despite a frozen Session owner."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-task--registry (make-hash-table :test 'equal))
           (che-task--loaded-p t) (che-task-auto-save nil)
           (session (che-session-create "frozen native end" 'kimi-code))
           (store (che-session-storage session))
           run started ended)
      (unwind-protect
          (cl-letf (((symbol-function 'che-agent--turn)
                     (lambda (_run) (setq started t))))
            (setq run (che-agent-start
                       (list :session session :provider 'kimi-code :model "k3-256k"
                             :track-task t :task-id "frozen-owned-task"
                             :on-event (lambda (event)
                                         (when (eq (plist-get event :type) 'agent-end)
                                           (setq ended event))))))
            (che-test-store-wait (lambda () started))
            (che-session-store--freeze store "fixture publication refusal")
            (che-agent--finish run 'error "fixture native failure")
            (should ended)
            (should (eq (plist-get ended :status) 'error))
            (should (eq (plist-get ended :task-outcome) 'failed))
            (should (eq (che-task-status (che-task-get "frozen-owned-task")) 'failed))
            (should (equal (che-session-metadata-get session 'activeTaskId)
                           "frozen-owned-task"))
            (should (che-session-store-frozen-p store)))
        (when run
          (che-run-intervention-unregister-runtime
           session (che-agent-run-state-run-id run) run))
        (che-test-store-close store))))))

(ert-deftest che-session-publication-check-retains-bounded-live-diagnostic ()
  "A real post-ACK mismatch keeps its safe category on the refused handle."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "private expected body" 'kimi-code))
           (store (che-session-storage session))
           (expected (encode-coding-string
                      (che-session--view-bytes (che-session--logical-view session))
                      'utf-8-unix))
           handle)
      (unwind-protect
          (progn
            (setf (che-session-name session) "private changed body")
            (setq handle
                  (che-test-store-submit-replace
                   session store :publication-check
                   (che-session-publication-check-create session expected)))
            (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
            (should (eq (che-session-store-handle-status handle) 'committed))
            (should-not (che-session-store-handle-published-p handle))
            (should (che-session-store-frozen-p store))
            (should (string-match-p "live checker JSON mismatch at byte [0-9]+"
                                    (che-session-store-handle-reason handle)))
            (should-not (string-match-p "private .* body"
                                        (che-session-store-handle-reason handle))))
        (che-test-store-close store))))))

(ert-deftest che-session-publication-check-retains-source-change-diagnostic ()
  "Source refusal retains its category and never publishes or exposes content."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "private capture" 'kimi-code))
           (store (che-session-storage session))
           (expected (encode-coding-string
                      (che-session--view-bytes (che-session--logical-view session))
                      'utf-8-unix))
           handle)
      (unwind-protect
          (cl-letf (((symbol-function 'che-session-publication-capture-matches-p)
                     (lambda (&rest _args) nil)))
            (setq handle
                  (che-test-store-submit-replace
                   session store :publication-check
                   (che-session-publication-check-create session expected)))
            (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
            (should-not (che-session-store-handle-published-p handle))
            (should (che-session-store-frozen-p store))
            (should (string-match-p "live checker captured source changed"
                                    (che-session-store-handle-reason handle))))
        (che-test-store-close store))))))

(ert-deftest che-session-append-refuses-invalid-continuation-before-storage ()
  "A wrong callback arity cannot commit ingress or poison its owner."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "callback admission" 'kimi))
           (store (che-session-storage session))
           (message (make-che-message :id "invalid-callback" :role :user
                                      :content "ingress" :timestamp '(27000 0 0 0))))
      (unwind-protect
          (progn
            (che-test-store-wait (lambda () (= 0 (che-session-store-pending store))))
            (should-error (che-session-append-messages-async
                           session (list message) (lambda (_handle) nil)))
            (should (= 0 (che-session-store-pending store)))
            (should-not (che-session-store-frozen-p store))
            (should-not (cl-find "invalid-callback" (che-session-messages session)
                                 :key #'che-message-id :test #'equal)))
        (che-test-store-close store))))))

(ert-deftest che-session-append-continuation-receives-value-and-handle ()
  "Valid ingress gets the documented pair after durable publication."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "callback pair" 'kimi))
           (store (che-session-storage session))
           (message (make-che-message :id "valid-callback" :role :user
                                      :content "ingress" :timestamp '(27000 0 0 0)))
           seen)
      (unwind-protect
          (let ((handle (che-session-append-messages-async
                         session (list message)
                         (lambda (committed handle)
                           (setq seen (list committed handle))))))
            (che-test-store-wait (lambda () seen))
            (should (che-session-p session))
            (should (eq handle (cadr seen)))
            (should (che-session-store-handle-published-p handle))
            (should (cl-find "valid-callback" (che-session-messages session)
                             :key #'che-message-id :test #'equal))
            (should-not (che-session-store-frozen-p store)))
        (che-test-store-close store))))))
