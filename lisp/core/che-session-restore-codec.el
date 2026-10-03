;;; che-session-restore-codec.el --- Owned restoration node codec -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/
;; A data codec only: no journal read, Session publication or effect authority.

(require 'cl-lib)
(require 'json)
(require 'subr-x)

(cl-defstruct (che-session-restore-codec
               (:constructor che-session-restore-codec-create))
  (chain (make-string 32 0)) (packets 0) (bytes 0) (records 0)
  (wire-limit (* 256 1024 1024)) (string-limit (* 1024 1024))
  (member-limit 65536) (depth-limit 128) (record-limit 100003)
  (object-entries (make-hash-table :test #'eq))
  stack record-index root root-ready closed)

(defun che-session-restore-codec--uint64 (value)
  "Encode nonnegative VALUE as exactly eight big-endian bytes."
  (unless (and (integerp value) (<= 0 value) (< value (expt 2 64)))
    (error "Invalid restoration counter"))
  (let ((bytes (make-string 8 0)) (index 7))
    (while (>= index 0)
      (aset bytes index (logand value 255))
      (setq value (ash value -8) index (1- index)))
    bytes))

(defun che-session-restore-codec-advance-chain (previous sequence packet)
  "Bind PREVIOUS digest, SEQUENCE and exact bounded PACKET bytes."
  (unless (and (stringp previous) (= (length previous) 32)
               (not (multibyte-string-p previous))
               (stringp packet) (not (multibyte-string-p packet))
               (<= 1 (length packet) 2048))
    (error "Invalid restoration chain input"))
  (secure-hash
   'sha256
   (concat "che/read-journal/node-chain/v1\0" previous
           (che-session-restore-codec--uint64 sequence)
           (che-session-restore-codec--uint64 (length packet))
           (secure-hash 'sha256 packet nil nil t)) nil nil t))

(defun che-session-restore-codec-chain-hex (codec)
  "Return CODEC's current packet-chain digest in lowercase hex."
  (mapconcat (lambda (byte) (format "%02x" byte))
             (che-session-restore-codec-chain codec) ""))

(defun che-session-restore-codec-close (codec)
  "Revoke CODEC and discard its private unfinished construction."
  (setf (che-session-restore-codec-object-entries codec) (make-hash-table :test #'eq)
        (che-session-restore-codec-closed codec) t
        (che-session-restore-codec-stack codec) nil
        (che-session-restore-codec-root codec) nil
        (che-session-restore-codec-root-ready codec) nil
        (che-session-restore-codec-record-index codec) nil))

(defun che-session-restore-codec--deliver (codec value)
  "Attach VALUE to CODEC's private root or current collection."
  (let ((frame (car (che-session-restore-codec-stack codec))))
    (if (null frame)
        (progn
          (when (che-session-restore-codec-root-ready codec)
            (error "Repeated restoration root"))
          (setf (che-session-restore-codec-root codec) value
                (che-session-restore-codec-root-ready codec) t))
      (pcase (aref frame 0)
        ('array
         (when (>= (aref frame 3) (aref frame 1)) (error "Excessive array members"))
         (aset (aref frame 2) (aref frame 3) value)
         (cl-incf (aref frame 3)))
        ('object
         (if (aref frame 4)
             (progn
               (puthash (aref frame 4) value (aref frame 2))
               (let ((cell (list (cons (aref frame 4) value))))
                 (if (aref frame 9) (setcdr (aref frame 9) cell)
                   (aset frame 8 cell))
                 (aset frame 9 cell))
               (aset frame 4 nil)
               (cl-incf (aref frame 3)))
           (unless (and (stringp value) (< (aref frame 3) (aref frame 1))
                        (eq (gethash value (aref frame 2) 'absent) 'absent))
             (error "Invalid or duplicate restoration key"))
           (aset frame 4 value)))
        (_ (error "Unexpected nested string node"))))))

(defun che-session-restore-codec--event (codec event)
  "Consume one closed grammar EVENT; return a completed private record wrapper."
  (unless (and (vectorp event) (= (length event) 2) (stringp (aref event 0)))
    (error "Invalid restoration node"))
  (let ((op (aref event 0)) (argument (aref event 1)))
    (unless (or (che-session-restore-codec-record-index codec)
                (equal op "record-start")) (error "Unowned restoration node"))
    (pcase op
      ("record-start"
       (unless (and (null (che-session-restore-codec-record-index codec))
                    (null (che-session-restore-codec-stack codec))
                    (not (che-session-restore-codec-root-ready codec))
                    (integerp argument) (= argument (che-session-restore-codec-records codec))
                    (< argument (che-session-restore-codec-record-limit codec)))
         (error "Invalid restoration record start"))
       (setf (che-session-restore-codec-record-index codec) argument)
       nil)
      ("record-end"
       (unless (and (integerp argument)
                    (= argument (che-session-restore-codec-record-index codec))
                    (che-session-restore-codec-root-ready codec)
                    (null (che-session-restore-codec-stack codec)))
         (error "Incomplete restoration record"))
       (let ((result (list (che-session-restore-codec-root codec))))
         (cl-incf (che-session-restore-codec-records codec))
         (setf (che-session-restore-codec-root codec) nil
               (che-session-restore-codec-root-ready codec) nil
               (che-session-restore-codec-record-index codec) nil)
         result))
      ((or "object-start" "array-start" "string-start")
       (when (or (and (null (che-session-restore-codec-stack codec))
                      (che-session-restore-codec-root-ready codec))
                 (and (che-session-restore-codec-stack codec)
                      (eq (aref (car (che-session-restore-codec-stack codec)) 0) 'string)))
         (error "Invalid nested restoration node"))
       (when (>= (length (che-session-restore-codec-stack codec))
                 (che-session-restore-codec-depth-limit codec)) (error "Excessive restoration depth"))
       (let (kind count value bytes)
         (if (equal op "string-start")
             (progn
               (unless (and (vectorp argument) (= (length argument) 2)
                            (integerp (aref argument 0)) (integerp (aref argument 1))
                            (<= 0 (aref argument 0) (aref argument 1)
                                (che-session-restore-codec-string-limit codec)))
                 (error "Excessive restoration string"))
               (setq kind 'string count (aref argument 0) bytes (aref argument 1)
                     value nil))
           (unless (and (integerp argument)
                        (<= 0 argument (che-session-restore-codec-member-limit codec)))
             (error "Excessive restoration collection"))
           (setq kind (if (equal op "object-start") 'object 'array)
                 count argument
                 value (if (eq kind 'object) (make-hash-table :test #'equal)
                         (make-vector count nil))))
         (push (vector kind count value 0 nil bytes 0 nil nil nil)
               (che-session-restore-codec-stack codec)))
       nil)
      ("string-part"
       (let ((frame (car (che-session-restore-codec-stack codec))))
         (unless (and frame (eq (aref frame 0) 'string) (stringp argument)
                      (<= (+ (aref frame 3) (length argument)) (aref frame 1))
                      (<= (+ (aref frame 6) (string-bytes argument)) (aref frame 5)))
           (error "Invalid restoration string part"))
         (let ((cell (list argument)))
           (if (aref frame 7) (setcdr (aref frame 7) cell)
             (aset frame 2 cell))
           (aset frame 7 cell))
         (cl-incf (aref frame 3) (length argument))
         (cl-incf (aref frame 6) (string-bytes argument)))
       nil)
      ((or "object-end" "array-end" "string-end")
       (let* ((frame (car (che-session-restore-codec-stack codec)))
              (kind (pcase op ("object-end" 'object) ("array-end" 'array) (_ 'string))))
         (unless (and (null argument) frame (eq (aref frame 0) kind)
                      (= (aref frame 3) (aref frame 1)) (null (aref frame 4))
                      (or (not (eq kind 'string)) (= (aref frame 6) (aref frame 5))))
           (error "Invalid restoration node end"))
         (when (eq kind 'object)
           (puthash (aref frame 2) (cons (aref frame 1) (aref frame 8))
                    (che-session-restore-codec-object-entries codec)))
         (pop (che-session-restore-codec-stack codec))
         (che-session-restore-codec--deliver
          codec (if (eq kind 'string) (apply #'concat (aref frame 2))
                  (aref frame 2))))
       nil)
      ("value"
       (unless (or (numberp argument) (memq argument '(nil t :json-false)))
         (error "Invalid restoration scalar"))
       (che-session-restore-codec--deliver codec argument)
       nil)
      (_ (error "Unknown restoration node")))))

(defun che-session-restore-codec-members (codec object)
  "Return CODEC's counted wire-order OBJECT members without scanning it.
This private index is revoked when the codec closes; it grants no authority."
  (let ((entry (and (hash-table-p object)
                    (gethash object (che-session-restore-codec-object-entries codec)))))
    (unless (and (not (che-session-restore-codec-closed codec)) entry
                 (= (car entry) (hash-table-count object)))
      (error "Unowned restoration object"))
    entry))

(defun che-session-restore-codec-feed (codec packet)
  "Consume one bounded PACKET and return completed private JSON records.
Records are construction data, never Session publication or read completion.
A malformed packet permanently revokes CODEC."
  (when (che-session-restore-codec-closed codec) (error "Restoration codec closed"))
  (condition-case nil
      (progn
        (unless (and (stringp packet) (not (multibyte-string-p packet))
                     (<= 1 (length packet) 2048)
                     (<= (+ (che-session-restore-codec-bytes codec) (length packet))
                         (che-session-restore-codec-wire-limit codec)))
          (error "Excessive restoration packet"))
        (let* ((text (decode-coding-string packet 'utf-8-unix))
               (events (json-parse-string text :array-type 'array
                                          :null-object nil :false-object :json-false))
               records)
          (unless (and (equal packet (encode-coding-string text 'utf-8-unix))
                       (not (string-match-p
                             (concat "[" (string #x110000) "-" (string #x3fffff) "]") text))
                       (vectorp events) (<= 1 (length events) 64))
            (error "Invalid restoration packet"))
          (dotimes (index (length events))
            (when-let* ((record (che-session-restore-codec--event codec (aref events index))))
              (push (car record) records)))
          (setf (che-session-restore-codec-chain codec)
                (che-session-restore-codec-advance-chain
                 (che-session-restore-codec-chain codec)
                 (che-session-restore-codec-packets codec) packet))
          (cl-incf (che-session-restore-codec-packets codec))
          (cl-incf (che-session-restore-codec-bytes codec) (length packet))
          (nreverse records)))
    (error (che-session-restore-codec-close codec)
           (error "Restoration data refused"))))

(defun che-session-restore-codec-finish (codec bytes packets records digest)
  "Verify manifest BYTES, PACKETS, RECORDS and DIGEST and close CODEC once.
The caller validates read-complete identity, schema and publication."
  (condition-case nil
      (progn
        (unless (and (not (che-session-restore-codec-closed codec))
                     (null (che-session-restore-codec-stack codec))
                     (null (che-session-restore-codec-record-index codec))
                     (not (che-session-restore-codec-root-ready codec))
                     (integerp bytes) (= bytes (che-session-restore-codec-bytes codec))
                     (integerp packets) (= packets (che-session-restore-codec-packets codec))
                     (integerp records) (= records (che-session-restore-codec-records codec))
                     (> records 0) (stringp digest)
                     (equal digest (che-session-restore-codec-chain-hex codec)))
          (error "Restoration completion conflict"))
        (che-session-restore-codec-close codec)
        t)
    (error (che-session-restore-codec-close codec)
           (error "Restoration data refused"))))

(defun che-session-restore-codec-encode (records &optional policy)
  "Encode JSON RECORDS in the batch worker using bounded POLICY node packets.
Return private packets and accounting, never journal or Session authority."
  (unless noninteractive (error "Restoration encoding requires owned batch work"))
  (let* ((policy (or policy (che-session-restore-codec-create)))
         (chain (make-string 32 0)) (count 0) (bytes 0) (record-count 0)
         (fragments nil) (fragment-count 0) (fragment-bytes 2) (packets nil))
    (cl-labels
        ((flush ()
           (when fragments
             (let ((packet (concat "[" (mapconcat #'identity (nreverse fragments) ",") "]")))
               (when (> (+ bytes (length packet))
                        (che-session-restore-codec-wire-limit policy))
                 (error "Excessive restoration output"))
               (setq chain (che-session-restore-codec-advance-chain chain count packet)
                     bytes (+ bytes (length packet)) count (1+ count))
               (push packet packets)
               (setq fragments nil fragment-count 0 fragment-bytes 2))))
         (emit (op argument)
           (let* ((part (encode-coding-string (json-encode (vector op argument)) 'utf-8-unix))
                  (extra (+ (length part) (if fragments 1 0))))
             (when (> (+ 2 (length part)) 2048) (error "Excessive restoration event"))
             (when (or (= fragment-count 64) (> (+ fragment-bytes extra) 2048))
               (flush) (setq extra (length part)))
             (push part fragments)
             (cl-incf fragment-count)
             (cl-incf fragment-bytes extra)))
         (node (value depth)
           (when (and (or (hash-table-p value) (vectorp value) (stringp value))
                      (> depth (che-session-restore-codec-depth-limit policy)))
             (error "Excessive restoration output depth"))
           (cond
            ((hash-table-p value)
             (when (> (hash-table-count value) (che-session-restore-codec-member-limit policy))
               (error "Excessive restoration output members"))
             (emit "object-start" (hash-table-count value))
             (maphash (lambda (key item)
                        (unless (stringp key) (error "Invalid restoration object key"))
                        (node key (1+ depth)) (node item (1+ depth))) value)
             (emit "object-end" nil))
            ((vectorp value)
             (when (> (length value) (che-session-restore-codec-member-limit policy))
               (error "Excessive restoration output members"))
             (emit "array-start" (length value))
             (dotimes (index (length value)) (node (aref value index) (1+ depth)))
             (emit "array-end" nil))
            ((stringp value)
             (when (> (string-bytes value) (che-session-restore-codec-string-limit policy))
               (error "Excessive restoration output string"))
             (emit "string-start" (vector (length value) (string-bytes value)))
             (let ((offset 0))
               (while (< offset (length value))
                 (let ((end (min (length value) (+ offset 248))))
                   (emit "string-part" (substring value offset end))
                   (setq offset end))))
             (emit "string-end" nil))
            ((or (numberp value) (memq value '(nil t :json-false))) (emit "value" value))
            (t (error "Invalid restoration JSON value")))))
      (dolist (record records)
        (when (>= record-count (che-session-restore-codec-record-limit policy))
          (error "Excessive restoration output records"))
        (emit "record-start" record-count)
        (node record 1)
        (emit "record-end" record-count)
        (cl-incf record-count))
      (flush))
    (list :packets (nreverse packets) :bytes bytes :packet-count count
          :records record-count
          :chain (mapconcat (lambda (byte) (format "%02x" byte)) chain ""))))

(defun che-session-restore-codec--raw-string-end (text start)
  "Locate the quote ending TEXT's validated string starting at START."
  (let ((search (1+ start)) end)
    (while (not end)
      (unless (string-match "\"" text search) (error "Unclosed raw restoration string"))
      (let ((quote (match-beginning 0)))
        (cond
         ((/= (aref text (1- quote)) ?\\) (setq end (1+ quote)))
         ((/= (aref text (- quote 2)) ?\\) (setq search (1+ quote)))
         ((/= (aref text (- quote 3)) ?\\) (setq end (1+ quote)))
         ((/= (aref text (- quote 4)) ?\\) (setq search (1+ quote)))
         (t
          (let ((cursor quote) (slashes 0))
            ;; Long runs use bounded native fragments, not a Lisp step per byte.
            (while (and (> cursor start) (= (aref text (1- cursor)) ?\\))
              (let* ((begin (max (1+ start) (- cursor 1024)))
                     (fragment (substring text begin cursor)))
                (if (string-match "[^\\\\]\\(\\\\*\\)\\'" fragment)
                    (progn (cl-incf slashes (- (match-end 1) (match-beginning 1)))
                           (setq cursor (+ begin (match-beginning 1))))
                  (cl-incf slashes (length fragment)) (setq cursor begin))))
            (if (zerop (% slashes 2)) (setq end (1+ quote)) (setq search (1+ quote))))))))
    end))

(defun che-session-restore-codec-check-json-keys (text)
  "Reject duplicate object keys in syntactically validated JSON TEXT.
Check before trusting a parsed hash table that can erase duplicate fields.
Native JSON parsing remains the syntax/value authority; this scan only
observes object membership.
Blocking scans are worker-only, never a parent event-loop callback."
  (unless (and (stringp text) (<= (string-bytes text) (* 8 1024 1024)))
    (error "Invalid raw restoration record"))
  (let ((position 0) stack (depth 0) (events 0))
    ;; Native searches skip scalar values and whole unescaped string runs.
    (while (string-match "[][{},\"]" text position)
      (when (> (cl-incf events) 2000000) (error "Raw restoration event quota"))
      (let* ((start (match-beginning 0)) (character (aref text start)))
        (setq position (1+ start))
        (pcase character
          ((or ?\{ ?\[)
           (when (> (cl-incf depth) 128) (error "Raw restoration depth quota"))
           (push (if (= character ?\{) (vector 'object t (make-hash-table :test #'equal) 0)
                   (vector 'array)) stack))
          ((or ?\} ?\])
           (unless (and stack (eq (aref (car stack) 0) (if (= character ?\}) 'object 'array)))
             (error "Invalid raw restoration structure"))
           (pop stack) (cl-decf depth))
          (?, (when (and stack (eq (aref (car stack) 0) 'object)) (aset (car stack) 1 t)))
          (?\"
           (let ((end (che-session-restore-codec--raw-string-end text start)))
             (when (and stack (eq (aref (car stack) 0) 'object) (aref (car stack) 1))
               (let ((frame (car stack)))
                 (when (or (> (cl-incf (aref frame 3)) 65536)
                           (> (- end start) (+ (* 6 1024 1024) 2)))
                   (error "Raw restoration key quota"))
                 (let ((key (json-parse-string (substring text start end))))
                   (unless (and (stringp key) (<= (string-bytes key) (* 1024 1024)))
                     (error "Invalid raw restoration key"))
                   (when (gethash key (aref frame 2)) (error "Duplicate raw restoration key"))
                   (puthash key t (aref frame 2)))
                 (aset frame 1 nil)))
             (setq position end))))))
    (when stack (error "Unclosed raw restoration structure"))
    t))

(provide 'che-session-restore-codec)
;;; che-session-restore-codec.el ends here
