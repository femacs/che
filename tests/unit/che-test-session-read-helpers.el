;;; che-test-session-read-helpers.el --- Owned native read fixtures -*- lexical-binding: t -*-
(require 'ert)
(require 'test-helper)
(require 'che-session-store)
(require 'che-session)
(defmacro che-test-read-isolated (&rest body)
  "Run BODY with fresh owner registries, acknowledgements and no auto-save."
  `(let ((che-session-store--stores (make-hash-table :test #'equal))
         (che-session-store--acknowledged (make-hash-table :test #'equal))
         (che-session-writer--owners (make-hash-table :test #'equal))
         (che-session-auto-save nil))
     ,@body))

(defun che-test-read-wait (predicate)
  "Pump only the batch test event loop until PREDICATE holds."
  (with-timeout (30 (ert-fail "Native journal read timed out"))
    (while (not (funcall predicate)) (accept-process-output nil 0.01))))

(defun che-test-read-close (store)
  "Close STORE's owned worker and wait until this runtime released it."
  (when store
    (let* ((writer (che-session-store-writer store))
           (key (che-session-writer-key writer)))
      (che-session-store-close store)
      (che-test-read-wait
       (lambda ()
         (or (not (gethash key che-session-writer--owners))
             (memq (che-session-writer-status writer)
                   '(indeterminate failed closed))))))))

(defun che-test-read-bytes (file)
  "Return the exact committed bytes of FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun che-test-read-digest (file)
  "Return the SHA-256 digest of the exact bytes of FILE."
  (secure-hash 'sha256 (che-test-read-bytes file)))

(defun che-test-read-write (file text)
  "Write TEXT as the complete committed bytes of FILE."
  (let ((coding-system-for-write 'binary))
    (with-temp-file file
      (set-buffer-multibyte nil)
      (insert (encode-coding-string text 'utf-8-unix)))))

(defun che-test-read-session (id revision run-id)
  "Return a current-schema fixture Session without live owner effects."
  (make-che-session :id id :name "fixture" :model-id 'default
                    :created-at (encode-time 0 0 12 3 10 2026)
                    :updated-at (encode-time 0 0 12 3 10 2026)
                    :branch-id "branch-fixture" :approval-mode 'inherit
                    :metadata `((sessionStoreContext
                                 (revision . ,revision)
                                 ,@(when run-id (list (cons 'runId run-id)))))))

(defun che-test-read-message (id text)
  "Return the complete current message record with ID and exact TEXT."
  (che-session--message-entry
   (make-che-message :id id :role :assistant :content text
                     :timestamp (encode-time 0 0 12 3 10 2026)
                     :branch-ids '("branch-fixture"))))

(defun che-test-read-record (id revision &optional run-id)
  "Return one complete state record for ID recording REVISION."
  (concat (json-encode (che-session--state-entry
                        (che-test-read-session id revision run-id))) "\n"))

(defun che-test-read-journal (id revision &optional run-id)
  "Return a current journal for ID whose last state records REVISION."
  (concat (json-encode (che-session--header-entry
                        (che-test-read-session id revision run-id))) "\n"
          (json-encode (che-test-read-message "m-1" "hello")) "\n"
          (che-test-read-record id revision run-id)))

(defun che-test-read-captured (file revision &optional run-id)
  "Return the captured baseline for the exact bytes of FILE at REVISION."
  (list :digest (che-test-read-digest file)
        :bytes (length (che-test-read-bytes file))
        :revision revision
        :run-id (or run-id "run-1")))

(defun che-test-read-admit (id root expectation)
  "Admit ID below ROOT against EXPECTATION and return (STORE . ADMISSION)."
  (let (result)
    (che-session-store-adopt-async
     id root expectation
     (lambda (store admission) (setq result (cons store admission))))
    (che-test-read-wait (lambda () result))
    ;; A refusal callback is not release of its native owner. The next
    ;; fixture case must not reopen that exact identity while it closes.
    (unless (car result)
      (let ((writer (gethash (che-session-store--key root id)
                            che-session-writer--owners)))
        (when (and writer (che-session-writer-closing writer))
          (che-test-read-wait
           (lambda () (not (gethash (che-session-writer-key writer)
                                   che-session-writer--owners)))))))
    result))

(defun che-test-read-setup (id revision &optional run-id)
  "Write a complete journal for ID at REVISION and return (FILE . ROOT)."
  (let* ((root (file-name-as-directory che-session-directory))
         (file (che-session-store-journal-path root id)))
    (che-test-read-write file (che-test-read-journal id revision run-id))
    (cons file root)))

(provide 'che-test-session-read-helpers)
