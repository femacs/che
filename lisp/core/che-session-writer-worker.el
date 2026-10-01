;;; che-session-writer-worker.el --- Owned batch persistence worker -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/
;; Blocking input and filesystem operations below run only in an owned batch
;; process.  Merely loading this file never starts a worker or touches a store.

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'che-session)

(defun che-session-writer-worker--keys (value keys)
  "Require VALUE to have exactly KEYS, including no duplicates."
  (unless (and (listp value) (= (length value) (length keys))
               (null (cl-set-exclusive-or (mapcar #'car value) keys)))
    (error "invalid object")))

(defun che-session-writer-worker--read ()
  "Read one bounded, data-only frame from the parent pipe."
  (let ((line (read-from-minibuffer "")))
    (when (> (string-bytes line) 4096) (error "oversized frame"))
    (json-parse-string line :object-type 'alist :array-type 'array
                       :null-object nil :false-object :json-false)))

(defun che-session-writer-worker--reply (token job kind seq &optional fields)
  "Emit a bounded reply for TOKEN, JOB, KIND and SEQ, with FIELDS."
  (let ((line (json-encode (append `((token . ,token) (jobId . ,job)
                                    (kind . ,kind) (seq . ,seq)) fields))))
    (when (> (string-bytes line) 4096) (error "oversized reply"))
    (princ line) (terpri)))

(defun che-session-writer-worker--directory (path)
  "Create private PATH when absent and reject symlink ownership."
  (when (file-symlink-p (directory-file-name path)) (error "symlink directory"))
  (unless (file-exists-p path)
    (che-session-writer-worker--mkdir path t)
    (set-file-modes path #o700))
  (unless (file-directory-p path) (error "invalid directory")))

(defun che-session-writer-worker--mkdir (path &optional parents)
  "Create PATH atomically with private modes; PARENTS allows ancestors."
  (let ((previous (default-file-modes)))
    (unwind-protect
        (progn (set-default-file-modes #o700) (make-directory path parents))
      (set-default-file-modes previous))))

(defun che-session-writer-worker--file (path)
  "Reject a symlink or nonregular existing PATH."
  (when (or (file-symlink-p path)
            (and (file-exists-p path) (not (file-regular-p path))))
    (error "invalid file"))
  path)

(defun che-session-writer-worker--bytes (file &optional start end)
  "Read bounded range START through END of FILE as exact bytes."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally (che-session-writer-worker--file file) nil start end)
    (buffer-string)))

(defun che-session-writer-worker--observe (file)
  "Observe FILE size, identity, timestamp and a bounded tail digest."
  (che-session-writer-worker--file file)
  (if-let* ((attrs (file-attributes file)))
      (let ((size (file-attribute-size attrs)))
        `((size . ,size) (inode . ,(format "%s" (file-attribute-inode-number attrs)))
          (modified . ,(format "%S" (file-attribute-modification-time attrs)))
          (tail . ,(secure-hash 'sha256
                               (che-session-writer-worker--bytes file (max 0 (- size 8192)) size)))))
    nil))

(defun che-session-writer-worker--atomic (file bytes)
  "Atomically write private BYTES to FILE in this worker."
  (che-session-writer-worker--file file)
  (let ((temporary (make-temp-file (expand-file-name ".write-" (file-name-directory file))))
        (coding-system-for-write 'binary) (write-region-inhibit-fsync nil))
    (unwind-protect
        (progn
          (set-file-modes temporary #o600)
          (write-region bytes nil temporary nil 'silent)
          (rename-file temporary file t))
      (when (file-exists-p temporary) (delete-file temporary)))))

(defun che-session-writer-worker--receipt (lease owner job)
  "Store the single OWNER/JOB receipt privately below LEASE."
  (let* ((value (append owner `((job . ,job))))
         (digest (secure-hash 'sha256 (encode-coding-string (json-encode value) 'utf-8-unix))))
    (che-session-writer-worker--atomic
     (expand-file-name "receipt.json" lease)
     (encode-coding-string (json-encode (append value `((digest . ,digest)))) 'utf-8-unix))))

(defun che-session-writer-worker--text (bytes)
  "Decode exact UTF-8 BYTES, refusing raw byte characters."
  (let ((text (decode-coding-string bytes 'utf-8-unix)))
    (unless (and (equal bytes (encode-coding-string text 'utf-8-unix))
                 (not (string-match-p (concat "[" (string #x110000) "-" (string #x3fffff) "]") text)))
      (error "invalid UTF-8"))
    text))

(defun che-session-writer-worker--records (bytes session-id replace existing)
  "Validate complete journal BYTES for SESSION-ID, REPLACE and EXISTING."
  (unless (and (> (length bytes) 0) (= (aref bytes (1- (length bytes))) ?\n))
    (error "incomplete records"))
  (let ((headers 0) (records 0))
    (dolist (line (split-string (che-session-writer-worker--text bytes) "\n" t))
      (let* ((record (json-parse-string line :object-type 'alist :array-type 'array
                                       :null-object nil :false-object :json-false))
             (type (alist-get 'type record)))
        (pcase type
          ("header"
           (che-session--assert-json-keys record che-session--header-json-keys "Session header")
           (unless (and (= headers 0) (= records 0) (equal (alist-get 'id record) session-id)
                        (or replace (not existing))) (error "foreign header"))
           (cl-incf headers))
          ("state" (che-session--assert-json-keys record che-session--state-json-keys "Session state"))
          ("message" (che-session--assert-json-keys record che-session--message-json-keys "Session message"))
          (_ (error "unknown record")))
        (cl-incf records)))
    (when (and (or replace (not existing)) (/= headers 1)) (error "missing header"))))

(defun che-session-writer-worker--digest-p (value)
  "Return non-nil for canonical SHA-256 VALUE."
  (and (stringp value) (string-match-p "\\`[0-9a-f]\\{64\\}\\'" value)))

(defun che-session-writer-worker--result-path (root session-id digest)
  "Derive a private payload path from ROOT, SESSION-ID and DIGEST."
  (unless (che-session-writer-worker--digest-p digest) (error "invalid digest"))
  (let* ((parent (expand-file-name "results/" root))
         (directory (expand-file-name session-id parent)))
    (che-session-writer-worker--directory parent)
    (che-session-writer-worker--directory directory)
    (che-session-writer-worker--file (expand-file-name digest directory))))

(defun che-session-writer-worker--resolve (bytes root session-id run-id limit)
  "Resolve ordered descriptors in BYTES under ROOT with exact ownership."
  (let ((refs (json-parse-string (che-session-writer-worker--text bytes)
                                 :object-type 'alist :array-type 'array :null-object nil))
        (total 0) results)
    (unless (vectorp refs) (error "invalid reference sequence"))
    (seq-doseq (ref refs)
      (if (null ref)
          (push nil results)
        (che-session-writer-worker--keys ref '(sessionId runId sha256 bytes))
        (let ((digest (alist-get 'sha256 ref)) (size (alist-get 'bytes ref)))
          (unless (and (equal (alist-get 'sessionId ref) session-id)
                       (equal (alist-get 'runId ref) run-id)
                       (che-session-writer-worker--digest-p digest)
                       (integerp size) (>= size 0) (<= (cl-incf total size) limit))
            (error "invalid reference"))
          (let* ((path (che-session-writer-worker--result-path root session-id digest))
                 (attrs (file-attributes path)))
            (unless (and attrs (= (file-attribute-size attrs) size)) (error "missing result"))
            (let ((payload (che-session-writer-worker--bytes path)))
              (unless (equal (secure-hash 'sha256 payload) digest) (error "changed result"))
              (push (che-session-writer-worker--text payload) results))))))
    (let ((output (encode-coding-string (json-encode (vconcat (nreverse results))) 'utf-8-unix)))
      (when (> (length output) limit) (error "excessive result output"))
      output)))

(defun che-session-writer-worker-run (root session-id token runtime limit)
  "Serve the registered ROOT/SESSION-ID owner TOKEN/RUNTIME with LIMIT bytes."
  (let* ((root (file-name-as-directory (expand-file-name root)))
         (journal (expand-file-name (concat session-id ".jsonl") root))
         (leases (expand-file-name ".writers/" root))
         (lease (expand-file-name session-id leases))
         (owner `((sessionId . ,session-id) (runtimeId . ,runtime) (token . ,token) (pid . ,(emacs-pid))))
         (buffer (generate-new-buffer " *Session write input*"))
         (write-region-inhibit-fsync nil)
         (claimed nil) (current nil) (sequence -1) (last-ordinal 0) output (output-position 0))
    (condition-case nil
        (progn
          (unless (and (file-name-absolute-p root)
                       (string-match-p "\\`[A-Za-z0-9_-]+\\'" session-id)
                       (<= (length token) 256) (> limit 0)) (error "invalid owner"))
          (che-session-writer-worker--directory root)
          (setq root (file-name-as-directory (file-truename root))
                journal (expand-file-name (concat session-id ".jsonl") root)
                leases (expand-file-name ".writers/" root)
                lease (expand-file-name session-id leases))
          (che-session-writer-worker--file journal)
          (che-session-writer-worker--directory leases)
          ;; Atomic directory creation is the exclusive claim.  Never steal it.
          (che-session-writer-worker--mkdir lease)
          (setq claimed t)
          (set-file-modes lease #o700)
          (che-session-writer-worker--receipt lease owner nil)
          (with-current-buffer buffer (set-buffer-multibyte nil))
          (che-session-writer-worker--reply token nil "hello" -1)
          (while t
            (let* ((frame (che-session-writer-worker--read))
                   (op (alist-get 'op frame)) (id (alist-get 'jobId frame))
                   (seq (alist-get 'seq frame)))
              (unless (equal (alist-get 'token frame) token) (error "foreign token"))
              (cond
               ((and (equal op "close") (null current))
                (che-session-writer-worker--keys frame '(op token jobId seq))
                (unless (and (null id) (eq seq -1)) (error "invalid close"))
                (delete-file (expand-file-name "receipt.json" lease))
                (delete-directory lease)
                (setq claimed nil)
                (che-session-writer-worker--reply token nil "closed" -1)
                (kill-buffer buffer) (kill-emacs 0))
               ((and (equal op "begin") (null current))
                (che-session-writer-worker--keys frame '(op token jobId seq kind bytes sha256 runId))
                (unless (and (stringp id) (<= (length id) 256)
                             (string-match (concat "\\`" (regexp-quote token) "\\.\\([1-9][0-9]*\\)\\'") id)
                             (> (string-to-number (match-string 1 id)) last-ordinal)
                             (eq seq 0) (member (alist-get 'kind frame)
                                               '("append-jsonl" "replace-jsonl" "put-result" "resolve-results"))
                             (integerp (alist-get 'bytes frame))
                             (<= 0 (alist-get 'bytes frame) limit)
                             (che-session-writer-worker--digest-p (alist-get 'sha256 frame)))
                  (error "invalid begin"))
                (setq last-ordinal (string-to-number (car (last (split-string id "\\.")))))
                (when (member (alist-get 'kind frame) '("put-result" "resolve-results"))
                  (unless (and (stringp (alist-get 'runId frame))
                               (< 0 (length (alist-get 'runId frame)) 257)) (error "missing Run")))
                (setq current (append frame `((before . ,(che-session-writer-worker--observe journal))))
                      sequence 1 output nil output-position 0)
                (with-current-buffer buffer (erase-buffer))
                (che-session-writer-worker--receipt lease owner (append current '((status . "received"))))
                (che-session-writer-worker--reply token id "begun" 0))
               ((and current (equal id (alist-get 'jobId current)) (integerp seq) (= seq sequence))
                (pcase op
                  ("chunk"
                   (che-session-writer-worker--keys frame '(op token jobId seq data))
                   (when output (error "unexpected input"))
                   (let ((bytes (base64-decode-string (alist-get 'data frame))))
                     (unless (and (<= (length bytes) 2048)
                                  (<= (+ (with-current-buffer buffer (buffer-size)) (length bytes))
                                      (alist-get 'bytes current))) (error "excessive chunk"))
                     (with-current-buffer buffer (goto-char (point-max)) (insert bytes)))
                   (che-session-writer-worker--reply token id "credit" seq))
                  ("commit"
                   (che-session-writer-worker--keys frame '(op token jobId seq))
                   (when output (error "duplicate commit"))
                   (let* ((bytes (with-current-buffer buffer (buffer-string)))
                          (kind (alist-get 'kind current))
                          (digest (alist-get 'sha256 current)))
                     (unless (and (= (length bytes) (alist-get 'bytes current))
                                  (equal (secure-hash 'sha256 bytes) digest)) (error "input mismatch"))
                     (cond
                      ((member kind '("append-jsonl" "replace-jsonl"))
                       (unless (equal (alist-get 'before current) (che-session-writer-worker--observe journal))
                         (error "journal conflict"))
                       (che-session-writer-worker--records bytes session-id (equal kind "replace-jsonl")
                                                          (let ((attrs (file-attributes journal)))
                                                            (and attrs (> (file-attribute-size attrs) 0))))
                       (if (equal kind "replace-jsonl")
                           (che-session-writer-worker--atomic journal bytes)
                         (when (and (file-exists-p journal) (> (file-attribute-size (file-attributes journal)) 0)
                                    (not (equal (che-session-writer-worker--bytes
                                                 journal (1- (file-attribute-size (file-attributes journal)))) "\n")))
                           (let ((coding-system-for-write 'binary)) (write-region "\n" nil journal 'append 'silent)))
                         (let ((coding-system-for-write 'binary) (old-mode (default-file-modes)))
                           (unwind-protect
                               (progn (set-default-file-modes #o600) (write-region bytes nil journal 'append 'silent))
                             (set-default-file-modes old-mode)))))
                      ((equal kind "put-result")
                       (che-session-writer-worker--text bytes)
                       (let ((file (che-session-writer-worker--result-path root session-id digest)))
                         (if (file-exists-p file)
                             (unless (and (= (file-attribute-size (file-attributes file)) (length bytes))
                                          (equal (secure-hash 'sha256 (che-session-writer-worker--bytes file)) digest))
                               (error "changed existing result"))
                           (che-session-writer-worker--atomic file bytes))))
                      ((equal kind "resolve-results")
                       (setq output (che-session-writer-worker--resolve bytes root session-id
                                                                       (alist-get 'runId current) limit))))
                     (che-session-writer-worker--receipt lease owner (append current '((status . "committed"))))
                     (if output
                         (che-session-writer-worker--reply token id "result-ready" seq
                                                          `((bytes . ,(length output))
                                                            (sha256 . ,(secure-hash 'sha256 output))))
                       (che-session-writer-worker--reply token id "committed" seq)
                       (setq current nil))))
                  ("pull"
                   (che-session-writer-worker--keys frame '(op token jobId seq))
                   (unless output (error "unexpected read"))
                   (if (= output-position (length output))
                       (progn (che-session-writer-worker--reply token id "read-complete" seq) (setq current nil))
                     (let ((end (min (length output) (+ output-position 2048))))
                       (che-session-writer-worker--reply token id "data" seq
                                                        `((data . ,(base64-encode-string
                                                                    (substring output output-position end) t))))
                       (setq output-position end))))
                  (_ (error "invalid operation")))
                (cl-incf sequence))
               (t (error "invalid phase"))))))
      (error
       ;; Keep claimed ownership and its last receipt for reconciliation.
       (che-session-writer-worker--reply token (and current (alist-get 'jobId current))
                                        (if claimed "failed" "owner-refused") sequence)
       (when (buffer-live-p buffer) (kill-buffer buffer))
       (kill-emacs 1)))))

(provide 'che-session-writer-worker)

(when (equal (car command-line-args-left) "--che-session-worker")
  (let ((args (cdr command-line-args-left)))
    (che-session-writer-worker-run (nth 0 args) (nth 1 args) (nth 2 args) (nth 3 args)
                                   (string-to-number (or (nth 4 args) "0")))))

;;; che-session-writer-worker.el ends here
