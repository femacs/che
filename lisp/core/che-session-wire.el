;;; che-session-wire.el --- Per-session event stream -*- lexical-binding: t; -*-

;;; Commentary:

;; What a session did, in order, on disk.
;;
;; Three streams, three readers, and they were one file until now.  The
;; context stream -- `che-session.el', `<id>.jsonl' -- holds what goes back
;; to the model: roles, final content, tool calls and results.  Diagnostics
;; -- `che-log.el' -- hold what the program did to itself.  Between them sat
;; a gap: what actually happened during a run, in order, per session.
;;
;; That gap was being filled by appending free text to one global file for
;; every session at once.  It reached 119MB, 106.6MB of which was 77 copies
;; of a single conversation, because the clause reporting an unhandled agent
;; event printed the event and every event carries the run, and the run
;; carries the session.  Nothing about that file could be queried: no
;; session id, no turn, no stable envelope, no rotation.
;;
;; So this is the third stream.  One file per session, one JSON object per
;; line, a fixed envelope around a typed payload.  A reader that meets a
;; kind it does not know skips the line, which is what lets a new event type
;; be added without changing anything that reads.
;;
;; The hard rule is that no unbounded value may enter it.  Large content is
;; already in the context stream, so this refers to it by id rather than
;; copying it, and a byte cap per record stands behind that as a backstop
;; for the day someone forgets.  Spec 009 has the reasoning.

;;; Code:

(require 'json)
(require 'cl-lib)
(require 'che-log)

(defconst che-session-wire-policy-profile 1
  "Policy profile declared by every normal session wire record.")

(defconst che-session-wire-policy-profiles
  '((1 . ((data_classification . "session-private-metadata")
          (retention_policy . "bounded-rotating-session-wire")
          (content_policy . "allowlisted-summary-only"))))
  "Definitions for compact session wire policy declarations.")

(defun che-session-wire-policy (profile)
  "Return the immutable policy definition for PROFILE, or nil if unknown."
  (copy-tree (alist-get profile che-session-wire-policy-profiles)))

(defcustom che-session-wire-enabled t
  "Whether sessions record their event stream to disk.

Off means a run leaves no trace of how it reached its answer, which is
what made \"why did this take three rounds\" unanswerable after the fact."
  :type 'boolean
  :group 'chat)

(defcustom che-session-wire-max-bytes (* 32 1024 1024)
  "Bytes a session's event stream may reach before it is archived.

Not a limit anyone is expected to hit; a limit so that nobody has to
notice.  Measured on other tools on this machine, an event log left
uncapped reached 2.7GB."
  :type 'integer
  :group 'chat)

(defcustom che-session-wire-max-record-bytes (* 64 1024)
  "Bytes one record may reach before its payload is replaced by a note.

The backstop for the rule that payloads stay bounded.  Records of 1.4MB
are what this exists to prevent, and they came from printing a structure
that reaches the whole session."
  :type 'integer
  :group 'chat)

(defvar che-session-wire--sequences (make-hash-table :test 'equal)
  "Session id to the last sequence number written.")

(defvar che-session-wire--sizes (make-hash-table :test 'equal)
  "Session id to bytes written, so a stat is not needed per record.")

(declare-function che-session-directory-name "che-session" ())

(defun che-session-wire--directory ()
  "Return the directory holding event streams.

A directory of its own, under the session directory, rather than files
named alongside the sessions: `che-session-list' finds sessions by
globbing `*.jsonl' and taking the base name, so a sibling stream would be
offered to `che-session-load' as a session on every listing."
  (expand-file-name
   "wire/"
   (if (boundp 'che-session-directory)
       (symbol-value 'che-session-directory)
     (expand-file-name "~/.che/sessions/"))))

(defun che-session-wire-file (session-id)
  "Return the event stream file for SESSION-ID."
  (expand-file-name (format "%s.jsonl" session-id)
                    (che-session-wire--directory)))

(defun che-session-wire--archive-file (session-id index)
  "Return archive INDEX of the event stream for SESSION-ID."
  (expand-file-name (format "%s.%d.jsonl" session-id index)
                    (che-session-wire--directory)))

(defun che-session-wire--next-archive-index (session-id)
  "Return the first unused archive index for SESSION-ID."
  (let ((index 1))
    (while (file-exists-p (che-session-wire--archive-file session-id index))
      (setq index (1+ index)))
    index))

(defun che-session-wire-forget (session-id)
  "Drop cached sequence and size for SESSION-ID.

The counters are a cache over the file, not the truth: dropping them
makes the next write measure the file again."
  (remhash session-id che-session-wire--sequences)
  (remhash session-id che-session-wire--sizes))

(defun che-session-wire--size (session-id)
  "Return bytes currently in SESSION-ID's event stream."
  (or (gethash session-id che-session-wire--sizes)
      (puthash session-id
               (let ((file (che-session-wire-file session-id)))
                 (if (file-exists-p file)
                     (file-attribute-size (file-attributes file))
                   0))
               che-session-wire--sizes)))

(defun che-session-wire--next-sequence (session-id)
  "Return the next sequence number for SESSION-ID.

Read from the file on first use, so a reopened session continues its
numbering rather than restarting it and making two records ambiguous."
  (let ((last (or (gethash session-id che-session-wire--sequences)
                  (puthash session-id
                           (che-session-wire--last-sequence session-id)
                           che-session-wire--sequences))))
    (puthash session-id (1+ last) che-session-wire--sequences)))

(defconst che-session-wire--tail-bytes 8192
  "Bytes read from the end of a stream to recover its sequence.")

(defun che-session-wire--current-record-p (record)
  "Return non-nil when RECORD has the sole current wire envelope."
  (and (listp record)
       (not (assq 'schema_version record))
       (integerp (alist-get 'seq record))
       (integerp (alist-get 'timestamp_ms record))
       (stringp (alist-get 'session_id record))
       (stringp (alist-get 'kind record))
       (integerp (alist-get 'policy record))
       (assq 'payload record)))

(defun che-session-wire--last-sequence (session-id)
  "Return the highest sequence in SESSION-ID's stream, or 0.

Read from the tail rather than the whole file: this runs when a session
is reopened, and the file it would otherwise read can be tens of
megabytes to answer a question the last line already answers."
  (let ((file (che-session-wire-file session-id)))
    (if (not (file-exists-p file))
        0
      (let* ((size (file-attribute-size (file-attributes file)))
             (from (max 0 (- size che-session-wire--tail-bytes))))
        (with-temp-buffer
          (insert-file-contents file nil from size)
          (goto-char (point-max))
          (let ((seq 0)
                (found nil))
            ;; Backwards to the first line that parses.  The first line of
            ;; the window is usually cut in half, and the last can be torn
            ;; by a crash mid-append.
            (while (and (not found) (> (point) (point-min)))
              (forward-line -1)
              (let* ((line (buffer-substring-no-properties
                            (point) (line-end-position)))
                     (record (and (not (string-empty-p line))
                                  (condition-case nil
                                      (let ((json-object-type 'alist)
                                            (json-array-type 'list)
                                            (json-key-type 'symbol))
                                        (json-read-from-string line))
                                    (error nil)))))
                (when (che-session-wire--current-record-p record)
                  (setq seq (alist-get 'seq record)
                        found t))))
            seq))))))

(defun che-session-wire--encode (session-id kind payload &optional context)
  "Return one line for KIND and PAYLOAD in SESSION-ID's stream.

CONTEXT is an alist merged into the envelope, for the identifiers that
group records rather than describe one -- a turn, a step.  It lives in
the envelope rather than the payload so that grouping does not depend on
knowing each kind's shape.

Encoded before the cap is applied, because the cap is about the bytes
that reach the file and a payload's size is not knowable from its shape."
  (let* ((seq (che-session-wire--next-sequence session-id))
         (stamp (round (* 1000 (float-time))))
         ;; One sequence number per record, taken once.  Taking it inside
         ;; the envelope meant the oversized branch consumed a second one
         ;; and left a hole, which reads as a lost event.
         (envelope
          (lambda (body)
            (json-encode
             (append
              (list (cons 'seq seq)
                    (cons 'timestamp_ms stamp)
                    (cons 'session_id session-id)
                    (cons 'kind (format "%s" kind))
                    (cons 'policy che-session-wire-policy-profile))
              context
              (list (cons 'payload body))))))
         (line (funcall envelope payload)))
    (concat
     (if (<= (string-bytes line) che-session-wire-max-record-bytes)
         line
       ;; Kept as a record rather than dropped: that a record was too
       ;; large is itself the finding, and a gap in the sequence would
       ;; read as a lost event instead of an oversized one.
       (funcall envelope
                (list (cons 'truncated t)
                      (cons 'original_bytes (string-bytes line)))))
     "\n")))

(defun che-session-wire--maybe-archive (session-id incoming)
  "Archive SESSION-ID's stream if INCOMING bytes would take it over."
  (let ((file (che-session-wire-file session-id)))
    (when (and (file-exists-p file)
               (> (+ (che-session-wire--size session-id) incoming)
                  che-session-wire-max-bytes))
      (let ((index (che-session-wire--next-archive-index session-id)))
        (rename-file file (che-session-wire--archive-file session-id index) t)
        (puthash session-id 0 che-session-wire--sizes)
        ;; Written into the fresh file, so following the stream backwards
        ;; from here leads to where the rest of it went.
        (che-session-wire--append
         session-id
         (che-session-wire--encode session-id 'wire-archived
                                    (list (cons 'index index))))))))

(defun che-session-wire--append (session-id line)
  "Append LINE to SESSION-ID's stream and account for its size.

A plain append, not the copy-and-rename the context stream uses: that
rewrites the whole file per record, which is quadratic in the number of
records, and an event stream has far more records than a transcript."
  (let ((coding-system-for-write 'utf-8)
        (file (che-session-wire-file session-id)))
    (unless (file-directory-p (file-name-directory file))
      (make-directory (file-name-directory file) t))
    (write-region line nil file t 'silent)
    (puthash session-id
             (+ (che-session-wire--size session-id) (string-bytes line))
             che-session-wire--sizes)))

(defun che-session-wire-record (session-id kind payload &optional context)
  "Record KIND with PAYLOAD in SESSION-ID's event stream.

PAYLOAD is an alist of scalars, identifiers and bounded summaries.  It is
never the place for a message body, a tool result, a buffer, a process or
a run: those are in the context stream, and this refers to them by id.
CONTEXT is envelope-level grouping, as in `che-session-wire--encode'."
  (when (and che-session-wire-enabled
             (stringp session-id)
             (not (string-empty-p session-id)))
    (condition-case err
        (let ((line (che-session-wire--encode session-id kind payload context)))
          (che-session-wire--maybe-archive session-id (string-bytes line))
          (che-session-wire--append session-id line)
          t)
      ;; Recording must not be able to break the run it is recording.
      (error
       (che-log "[WIRE] Could not record %s: %s"
                 kind (error-message-string err))
       nil))))

(defun che-session-wire--read-file (file &optional kinds)
  "Return readable records from FILE, optionally limited to KINDS."
  (let ((records nil)
        (kind-names (and kinds
                         (mapcar (lambda (kind) (format "%s" kind)) kinds))))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (not (eobp))
          (let ((line (buffer-substring-no-properties
                       (line-beginning-position) (line-end-position))))
            (unless (string-empty-p line)
              (let ((record (condition-case nil
                                (let ((json-object-type 'alist)
                                      (json-array-type 'list)
                                      (json-key-type 'symbol))
                                  (json-read-from-string line))
                              (error nil))))
                (when (and (che-session-wire--current-record-p record)
                           (or (null kind-names)
                               (member (alist-get 'kind record) kind-names)))
                  (push record records)))))
          (forward-line 1))))
    (nreverse records)))

(defun che-session-wire-read (session-id &optional kinds)
  "Return the records in SESSION-ID's current stream, oldest first.

KINDS, when given, keeps only those kinds.  A line that does not parse is
skipped rather than raised: an append-only stream can end mid-line if
Emacs died while writing, and one torn line at the end is not a reason to
refuse the rest of the history."
  (che-session-wire--read-file
   (che-session-wire-file session-id) kinds))

(defun che-session-wire--archive-files (session-id)
  "Return SESSION-ID archive paths in numeric index order."
  (let* ((directory (che-session-wire--directory))
         (regexp
          (format "\\`%s\\.\\([0-9]+\\)\\.jsonl\\'"
                  (regexp-quote session-id)))
         files)
    (when (file-directory-p directory)
      (dolist (name (directory-files directory nil regexp))
        (when (string-match regexp name)
          (push (cons (string-to-number (match-string 1 name))
                      (expand-file-name name directory))
                files))))
    (mapcar #'cdr
            (sort files (lambda (left right) (< (car left) (car right)))))))

(defun che-session-wire-read-all (session-id &optional kinds)
  "Return every readable record for SESSION-ID in sequence order.

Numbered archives and the current stream are one logical history.  Torn
lines are skipped independently in each file.  KINDS is applied after
ordering so archive boundaries cannot change filtering behavior."
  (let ((records nil)
        (position 0)
        (kind-names (and kinds
                         (mapcar (lambda (kind) (format "%s" kind)) kinds))))
    (dolist (file (append (che-session-wire--archive-files session-id)
                          (list (che-session-wire-file session-id))))
      (dolist (record (che-session-wire--read-file file))
        (push (cons (setq position (1+ position)) record) records)))
    (setq records
          (sort records
                (lambda (left right)
                  (let ((ls (alist-get 'seq (cdr left)))
                        (rs (alist-get 'seq (cdr right))))
                    (cond ((and (numberp ls) (numberp rs))
                           (if (= ls rs)
                               (< (car left) (car right))
                             (< ls rs)))
                          ((numberp ls) t)
                          ((numberp rs) nil)
                          (t (< (car left) (car right))))))))
    (let ((ordered (mapcar #'cdr records)))
      (if (null kind-names)
          ordered
        (seq-filter
         (lambda (record)
           (member (alist-get 'kind record) kind-names))
         ordered)))))

(provide 'che-session-wire)
;;; che-session-wire.el ends here
