;;; che-session-publication-json.el --- Bounded exact JSON comparison -*- lexical-binding: t -*-
;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/
;; Data comparison only; inputs must be privately captured by the owning caller.
(require 'cl-lib)
(require 'json)

(defconst che-session-publication-json--integer-bound (ash 1 4096))
(defconst che-session-publication-json--escapes
  '((?\" . ?\") (?\\ . ?\\) (?b . ?\b) (?f . ?\f)
    (?n . ?\n) (?r . ?\r) (?t . ?\t)))

(cl-defstruct (che-session-publication-json (:constructor che-session-publication-json--create))
  work expected timer callback deadline (generation 0) completed encoder chunk closed
  output-parts (output-bytes 0)
  (offset 0) (nodes 0) (outcome 'pending) (fragment-chars 1024)
  (active (make-hash-table :test #'eq))
  (node-limit 2000000) (byte-limit (* 64 1024 1024)))

(defun che-session-publication-json-create (value expected)
  "Compare privately captured JSON VALUE to independent UTF8 bytes EXPECTED.
Neither input may be mutated during comparison. This grants no publication,
ownership, schema, predecessor provenance or permission authority."
  (unless (and (stringp expected) (not (multibyte-string-p expected))
               (<= (length expected) (* 64 1024 1024)))
    (error "Invalid private JSON baseline"))
  (che-session-publication-json--create :expected expected
                                       :work (list (vector 'visit value 0))))

(defun che-session-publication-json-create-records (records expected)
  "Compare private JSONL RECORDS to independent EXPECTED UTF8 bytes.
Each record terminates with exactly one newline. Inputs remain caller-owned
immutable captured data; this component grants no adoption authority."
  (let ((cursor (che-session-publication-json-create nil expected)))
    (setf (che-session-publication-json-work cursor)
          (list (vector 'records records 0)))
    cursor))

(defun che-session-publication-json-create-records-encoder (records)
  "Encode private immutable JSONL RECORDS with one-fragment backpressure.
Consume each chunk before stepping again. This grants no I/O, ownership,
storage acknowledgement or publication authority and constructs no full string."
  (che-session-publication-json--create
   :encoder t :work (list (vector 'records records 0))))

(defun che-session-publication-json-take-chunk (cursor)
  "Take CURSOR's owned UTF8 fragment once, or nil when none is ready.
The consumer owns the returned bytes. Closed/non-encoder cursors refuse."
  (unless (and (che-session-publication-json-encoder cursor)
               (not (che-session-publication-json-closed cursor)))
    (error "Invalid JSON encoder consumption"))
  (prog1 (che-session-publication-json-chunk cursor)
    (setf (che-session-publication-json-chunk cursor) nil)))

(defun che-session-publication-json--settle (cursor outcome)
  "Settle CURSOR with OUTCOME, releasing private references."
  (setf (che-session-publication-json-outcome cursor) outcome
        (che-session-publication-json-work cursor) nil
        (che-session-publication-json-expected cursor) nil
        (che-session-publication-json-chunk cursor) nil
        (che-session-publication-json-output-parts cursor) nil
        (che-session-publication-json-output-bytes cursor) 0
        (che-session-publication-json-active cursor) (make-hash-table :test #'eq))
  outcome)

(defun che-session-publication-json--notify (cursor)
  "Deliver CURSOR's terminal data outcome once, without adoption authority."
  (when (and (che-session-publication-json-callback cursor)
             (not (che-session-publication-json-completed cursor)))
    (let ((callback (che-session-publication-json-callback cursor)))
      (setf (che-session-publication-json-completed cursor) t
            (che-session-publication-json-callback cursor) nil)
      (condition-case nil
          (funcall callback (che-session-publication-json-outcome cursor))
        (error nil)))))

(defun che-session-publication-json-close (cursor)
  "Revoke unfinished CURSOR and its owned scheduled callback once."
  (cl-incf (che-session-publication-json-generation cursor))
  (setf (che-session-publication-json-closed cursor) t
        (che-session-publication-json-chunk cursor) nil)
  (when (timerp (che-session-publication-json-timer cursor))
    (cancel-timer (che-session-publication-json-timer cursor)))
  (setf (che-session-publication-json-timer cursor) nil)
  (when (eq (che-session-publication-json-outcome cursor) 'pending)
    (che-session-publication-json--settle cursor 'cancelled))
  (che-session-publication-json--notify cursor))

(defun che-session-publication-json--schedule (cursor)
  "Schedule exactly one owned CURSOR tick, or settle a scheduling failure."
  (cl-incf (che-session-publication-json-generation cursor))
  (condition-case nil
      (setf (che-session-publication-json-timer cursor)
            (run-at-time 0.001 nil #'che-session-publication-json--tick cursor
                         (che-session-publication-json-generation cursor)))
    (error (che-session-publication-json--settle cursor 'refused)
           (che-session-publication-json--notify cursor))))

(defun che-session-publication-json--tick (cursor generation)
  "Run one owned slice for CURSOR at GENERATION, then yield before rescheduling."
  (when (and (= generation (che-session-publication-json-generation cursor))
             (che-session-publication-json-callback cursor)
             (not (che-session-publication-json-completed cursor)))
    (setf (che-session-publication-json-timer cursor) nil)
    (when (eq (che-session-publication-json-outcome cursor) 'pending)
      (if (>= (float-time) (che-session-publication-json-deadline cursor))
          (che-session-publication-json--settle cursor 'timeout)
        (che-session-publication-json-step cursor)
        (when (>= (float-time) (che-session-publication-json-deadline cursor))
          (che-session-publication-json--settle cursor 'timeout))))
    (when (= generation (che-session-publication-json-generation cursor))
      (if (eq (che-session-publication-json-outcome cursor) 'pending)
          ;; One shot, scheduled AFTER this slice. Repeating timers can catch up
          ;; indefinitely when a slice costs more than their original interval.
          (che-session-publication-json--schedule cursor)
        (che-session-publication-json--notify cursor)))))

(defun che-session-publication-json-start (cursor continuation &optional timeout)
  "Schedule CURSOR without waits; CONTINUATION receives one terminal symbol.
TIMEOUT defaults to120seconds and must be positive and at most120. One owned
one-shot timer follows each bounded slice. The caller still owns live-source
stability, serialized predecessor, runtime/control and publication adjudication."
  (let ((seconds (or timeout 120)))
    (unless (and (eq (che-session-publication-json-outcome cursor) 'pending)
                 (not (che-session-publication-json-encoder cursor))
                 (null (che-session-publication-json-callback cursor))
                 (functionp continuation) (numberp seconds) (< 0 seconds) (<= seconds 120))
      (error "Invalid JSON comparison scheduling"))
    (setf (che-session-publication-json-callback cursor) continuation
          (che-session-publication-json-deadline cursor) (+ (float-time) seconds))
    (che-session-publication-json--schedule cursor)
    cursor))

(defun che-session-publication-json--flush (cursor)
  "Publish CURSOR's bounded accumulated fragments as one owned chunk."
  (when (che-session-publication-json-output-parts cursor)
    (when (che-session-publication-json-chunk cursor)
      (error "Unconsumed JSON encoder fragment"))
    (setf (che-session-publication-json-chunk cursor)
          (apply #'concat (nreverse (che-session-publication-json-output-parts cursor)))
          (che-session-publication-json-output-parts cursor) nil
          (che-session-publication-json-output-bytes cursor) 0)))

(defun che-session-publication-json--escape-string (text)
  "Return TEXT as exact canonical JSON under the 1024-character fragment bound.
Escape directly in a string so short fields do not create temporary buffers.
The control-character class is the same one used by Emacs JSON encoding."
  (unless (and (stringp text) (<= (length text) 1024))
    (error "JSON string fragment quota"))
  (concat
   "\""
   (replace-regexp-in-string
    (rx (in ?\" ?\\ cntrl))
    (lambda (match)
      (let* ((character (aref match 0))
             (short (car (rassq character che-session-publication-json--escapes))))
        (if short (string ?\\ short)
          (format "\\u%04x" character))))
    text t t)
   "\""))

(defun che-session-publication-json--emit (cursor text)
  "Compare or accumulate bounded TEXT at CURSOR's exact byte offset."
  (when (> (length text) 6144) (error "JSON fragment quota"))
  (let* ((bytes (encode-coding-string text 'utf-8-unix))
         (start (che-session-publication-json-offset cursor))
         (end (+ start (length bytes)))
         (expected (che-session-publication-json-expected cursor)))
    (unless (and (<= (length bytes) 6144)
                 (equal text (decode-coding-string bytes 'utf-8-unix)))
      (error "Invalid UTF8 fragment"))
    (when (> end (che-session-publication-json-byte-limit cursor)) (error "JSON byte quota"))
    (if (che-session-publication-json-encoder cursor)
        (progn
          (when (che-session-publication-json-chunk cursor)
            (error "Unconsumed JSON encoder fragment"))
          (if (> (+ (che-session-publication-json-output-bytes cursor)
                    (length bytes)) 6144)
              (progn
                (che-session-publication-json--flush cursor)
                ;; Retry only this encoding fragment after its predecessor is consumed.
                (che-session-publication-json--push cursor (vector 'literal text)))
            (push bytes (che-session-publication-json-output-parts cursor))
            (cl-incf (che-session-publication-json-output-bytes cursor) (length bytes))
            (setf (che-session-publication-json-offset cursor) end)
            (when (>= (che-session-publication-json-output-bytes cursor) 6144)
              (che-session-publication-json--flush cursor))))
      (if (and (<= end (length expected))
               (eq t (compare-strings bytes nil nil expected start end nil)))
          (setf (che-session-publication-json-offset cursor) end)
        (che-session-publication-json--settle cursor 'conflict)))))

(defun che-session-publication-json--push (cursor frame)
  "Schedule FRAME in CURSOR."
  (push frame (che-session-publication-json-work cursor)))

(defun che-session-publication-json--string (cursor value &optional key)
  "Schedule bounded encoding of stringlike VALUE, honoring KEY semantics."
  (let ((text (cond ((stringp value) value)
                    ((keywordp value) (substring (symbol-name value) 1))
                    ((symbolp value) (symbol-name value))
                    (t (error "Invalid JSON key")))))
    (unless (<= (string-bytes text) (* 1024 1024)) (error "JSON string quota"))
    (if (< (length text) (che-session-publication-json-fragment-chars cursor))
        (che-session-publication-json--push cursor (vector 'quoted-string text))
      (che-session-publication-json--push cursor (vector 'literal "\""))
      (che-session-publication-json--push cursor (vector 'string text 0 key))
      (che-session-publication-json--push cursor (vector 'literal "\"")))))

(defconst che-session-publication-json--invalid-scalar-regexp
  (concat "[^" (string 0) "-" (string #xd7ff)
          (string #xe000) "-" (string #x10ffff) "]")
  "Native character-class rejection of surrogates and non-Unicode Emacs chars.
This does not change UTF8 byte verification or the bounded fragment quota.")

(defun che-session-publication-json--unicode (text)
  "Validate one bounded TEXT fragment as Unicode scalar values."
  ;; Scalar validity has no case semantics.  Avoid constructing the large
  ;; character class's case-fold closure on its first match.
  (let ((case-fold-search nil))
    (when (string-match-p che-session-publication-json--invalid-scalar-regexp text)
      (error "Invalid Unicode string"))))

(defun che-session-publication-json--advance (cursor)
  "Advance one bounded node, collection member or string fragment."
  (let* ((frame (pop (che-session-publication-json-work cursor))) (kind (aref frame 0)))
    (when (> (cl-incf (che-session-publication-json-nodes cursor))
             (che-session-publication-json-node-limit cursor)) (error "JSON node quota"))
    (pcase kind
      ('records
       (let ((items (aref frame 1)) (count (aref frame 2)))
         (when items
           (unless (and (consp items) (< count 100002)) (error "JSONL record quota/shape"))
           (aset frame 1 (cdr items)) (aset frame 2 (1+ count))
           (che-session-publication-json--push cursor frame)
           (che-session-publication-json--push cursor (vector 'literal "\n"))
           (che-session-publication-json--push cursor (vector 'visit (car items) 0)))))
      ('literal (che-session-publication-json--emit cursor (aref frame 1)))
      ('quoted-string
       (che-session-publication-json--unicode (aref frame 1))
       (che-session-publication-json--emit cursor (che-session-publication-json--escape-string (aref frame 1))))
      ('string
       (let* ((text (aref frame 1)) (start (aref frame 2))
              (end (min (length text) (+ start (che-session-publication-json-fragment-chars cursor)))))
         (when (< start end)
           (let ((piece (substring-no-properties text start end)))
             (che-session-publication-json--unicode piece)
             (aset frame 2 end)
             (che-session-publication-json--push cursor frame)
             ;; Encoding bounded substrings preserves Emacs' exact escaping,
             ;; including DEL/control characters, without a whole-string pass.
             (che-session-publication-json--emit
              cursor (substring (che-session-publication-json--escape-string piece) 1 -1))))))
      ('end
       (remhash (aref frame 1) (che-session-publication-json-active cursor))
       (che-session-publication-json--emit cursor (aref frame 2)))
      ('classify
       (let ((items (aref frame 2)) (count (aref frame 6)))
         (if items
             (progn
               (unless (and (consp items) (< count 65536)) (error "JSON list quota/shape"))
               (unless (and (consp (car items)) (atom (caar items))) (aset frame 3 nil))
               (when (and (= (aref frame 5) 0) (not (keywordp (car items)))) (aset frame 4 nil))
               (aset frame 5 (- 1 (aref frame 5)))
               (aset frame 6 (1+ count)) (aset frame 2 (cdr items))
               (che-session-publication-json--push cursor frame))
           (let* ((mode (cond ((aref frame 3) 'alist)
                              ((and (aref frame 4) (= (aref frame 5) 0)) 'plist)
                              (t 'list)))
                  (object (memq mode '(alist plist))))
             (che-session-publication-json--push cursor
              (vector 'end (aref frame 1) (if object "}" "]")))
             (che-session-publication-json--push cursor
              (vector 'members (aref frame 1) mode 0 (aref frame 7)))
             (che-session-publication-json--emit cursor (if object "{" "["))))))
      ('members
       (let* ((items (aref frame 1)) (mode (aref frame 2)) (index (aref frame 3))
              (depth (aref frame 4)) (array (eq mode 'vector))
              (present (if array (< index (length items)) (consp items))))
         (when present
           (let ((value (if array (aref items index)
                          (pcase mode ('alist (cdar items)) ('plist (cadr items)) (_ (car items)))))
                 (key (pcase mode ('alist (caar items)) ('plist (car items)))))
             (aset frame 1 (if array items (if (eq mode 'plist) (cddr items) (cdr items))))
             (aset frame 3 (1+ index))
             (che-session-publication-json--push cursor frame)
             (che-session-publication-json--push cursor (vector 'visit value (1+ depth)))
             (when (memq mode '(alist plist))
               (che-session-publication-json--push cursor (vector 'literal ":"))
               (che-session-publication-json--string cursor key t))
             (when (> index 0) (che-session-publication-json--push cursor (vector 'literal ",")))))))
      ('visit
       (let ((value (aref frame 1)) (depth (aref frame 2)))
         (when (> depth 128) (error "JSON depth quota"))
         (cond
          ((memq value '(nil t :json-false))
           (che-session-publication-json--emit cursor (json-encode value)))
          ((or (stringp value) (symbolp value)) (che-session-publication-json--string cursor value))
          ((numberp value)
           (unless (if (integerp value) (and (< (- che-session-publication-json--integer-bound) value)
                          (< value che-session-publication-json--integer-bound))
                     (and (= value value) (<= (abs value) 1.7976931348623157e+308)))
             (error "JSON numeric quota"))
           (che-session-publication-json--emit cursor (json-encode value)))
          ((hash-table-p value)
           (unless (zerop (hash-table-count value)) (error "Unnormalized JSON object"))
           (che-session-publication-json--emit cursor "{}"))
          ((or (consp value) (vectorp value))
           (when (gethash value (che-session-publication-json-active cursor)) (error "Cyclic JSON input"))
           (puthash value t (che-session-publication-json-active cursor))
           (if (consp value)
               (che-session-publication-json--push cursor (vector 'classify value value t t 0 0 depth))
             (when (> (length value) 65536) (error "JSON array quota"))
             (che-session-publication-json--push cursor (vector 'end value "]"))
             (che-session-publication-json--push cursor (vector 'members value 'vector 0 depth))
             (che-session-publication-json--emit cursor "[")))
          (t (error "Unsupported JSON input")))))
      (_ (error "Invalid JSON comparison work")))))

(defun che-session-publication-json-step (cursor &optional nodes seconds)
  "Advance at most NODES/default64 under soft SECONDS/default2ms.
Return pending, equal/encoded, conflict or refused. A held encoder chunk stops
advancement; completion requires consumed output. Terminal cursors cannot step.
The exact byte result is not source stability, predecessor or publication proof."
  (unless (and (not (che-session-publication-json-closed cursor))
               (eq (che-session-publication-json-outcome cursor) 'pending))
    (error "JSON comparison already terminal"))
  (condition-case nil
      (let ((limit (or nodes 64)) (budget (or seconds 0.002)) (start (float-time)) (count 0)
            (json-null nil) (json-false :json-false)
            (json-special-chars che-session-publication-json--escapes)
            (json-encoding-pretty-print nil) (json-encoding-object-sort-predicate nil)
            (json-encoding-separator ",") (float-output-format nil))
        (unless (and (integerp limit) (<= 1 limit 64) (numberp budget) (> budget 0))
          (error "Invalid JSON comparison budget"))
        (unless (and (integerp (che-session-publication-json-fragment-chars cursor))
                     (<= 1 (che-session-publication-json-fragment-chars cursor) 1024))
          (error "Invalid JSON fragment budget"))
        (when (> (che-session-publication-json-offset cursor)
                 (che-session-publication-json-byte-limit cursor))
          (error "JSON byte quota"))
        (while (and (eq (che-session-publication-json-outcome cursor) 'pending)
                    (null (che-session-publication-json-chunk cursor))
                    (che-session-publication-json-work cursor) (< count limit)
                    (< (- (float-time) start) budget))
          (che-session-publication-json--advance cursor) (cl-incf count))
        (when (and (che-session-publication-json-encoder cursor)
                   (eq (che-session-publication-json-outcome cursor) 'pending))
          (che-session-publication-json--flush cursor))
        (when (and (eq (che-session-publication-json-outcome cursor) 'pending)
                   (null (che-session-publication-json-chunk cursor))
                   (null (che-session-publication-json-work cursor)))
          (che-session-publication-json--settle
           cursor (if (che-session-publication-json-encoder cursor) 'encoded
                    (if (= (che-session-publication-json-offset cursor)
                           (length (che-session-publication-json-expected cursor))) 'equal 'conflict))))
        (che-session-publication-json-outcome cursor))
    (error (che-session-publication-json--settle cursor 'refused))))

(cl-defstruct (che-session-publication-json-pair
               (:constructor che-session-publication-json-pair--create))
  left right left-chunk right-chunk (left-offset 0) (right-offset 0) (outcome 'pending))

(defun che-session-publication-json-pair-create (left right)
  "Compare private JSONL LEFT and RIGHT without full encoded strings.
Inputs stay immutable. Equality does not authorize publication."
  (che-session-publication-json-pair--create
   :left (che-session-publication-json-create-records-encoder left)
   :right (che-session-publication-json-create-records-encoder right)))

(defun che-session-publication-json-pair--settle (pair outcome)
  "Release PAIR's two private streams with terminal OUTCOME."
  (che-session-publication-json-close (che-session-publication-json-pair-left pair))
  (che-session-publication-json-close (che-session-publication-json-pair-right pair))
  (setf (che-session-publication-json-pair-left-chunk pair) nil
        (che-session-publication-json-pair-right-chunk pair) nil
        (che-session-publication-json-pair-outcome pair) outcome)
  outcome)

(defun che-session-publication-json-pair-close (pair)
  "Cancel pending PAIR, releasing only its private streams."
  (when (eq (che-session-publication-json-pair-outcome pair) 'pending)
    (che-session-publication-json-pair--settle pair 'cancelled)))

(defun che-session-publication-json-pair-step (pair)
  "Advance each needed PAIR stream once and compare one bounded fragment.
At most two encoder slices run; each has its own soft2ms budget. The owner
must schedule/cancel this operation and revalidate live source stability."
  (unless (eq (che-session-publication-json-pair-outcome pair) 'pending)
    (error "JSON pair already terminal"))
  (condition-case nil
      (let ((left (che-session-publication-json-pair-left pair))
            (right (che-session-publication-json-pair-right pair)))
        (unless (che-session-publication-json-pair-left-chunk pair)
          (when (eq (che-session-publication-json-outcome left) 'pending)
            (che-session-publication-json-step left))
          (setf (che-session-publication-json-pair-left-chunk pair)
                (che-session-publication-json-take-chunk left)))
        (unless (che-session-publication-json-pair-right-chunk pair)
          (when (eq (che-session-publication-json-outcome right) 'pending)
            (che-session-publication-json-step right))
          (setf (che-session-publication-json-pair-right-chunk pair)
                (che-session-publication-json-take-chunk right)))
        (unless (and (memq (che-session-publication-json-outcome left) '(pending encoded))
                     (memq (che-session-publication-json-outcome right) '(pending encoded)))
          (error "JSON pair input refused"))
        (let ((a (che-session-publication-json-pair-left-chunk pair))
              (b (che-session-publication-json-pair-right-chunk pair))
              (x (che-session-publication-json-pair-left-offset pair))
              (y (che-session-publication-json-pair-right-offset pair)))
          (cond
           ((and a b)
            (let ((count (min (- (length a) x) (- (length b) y))))
              (if (not (eq t (compare-strings a x (+ x count) b y (+ y count) nil)))
                  (che-session-publication-json-pair--settle pair 'conflict)
                (cl-incf x count) (cl-incf y count)
                (when (= x (length a))
                  (setq x 0) (setf (che-session-publication-json-pair-left-chunk pair) nil))
                (when (= y (length b))
                  (setq y 0) (setf (che-session-publication-json-pair-right-chunk pair) nil))
                (setf (che-session-publication-json-pair-left-offset pair) x
                      (che-session-publication-json-pair-right-offset pair) y))))
           ((and (eq (che-session-publication-json-outcome left) 'encoded)
                 (eq (che-session-publication-json-outcome right) 'encoded))
            (che-session-publication-json-pair--settle pair 'equal))
           ((or (and b (eq (che-session-publication-json-outcome left) 'encoded))
                (and a (eq (che-session-publication-json-outcome right) 'encoded)))
            (che-session-publication-json-pair--settle pair 'conflict))))
        (che-session-publication-json-pair-outcome pair))
    (error (che-session-publication-json-pair--settle pair 'refused))))

(provide 'che-session-publication-json)
;;; che-session-publication-json.el ends here
