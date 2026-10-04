;;; che-session-index.el --- What sessions exist -*- lexical-binding: t; -*-

;;; Commentary:

;; Answering "what sessions are there" without reading all of them.
;;
;; `che-session-list' answers it by loading every session file in full and
;; sorting the results, so the cost of naming a session is the cost of
;; parsing every message of every session ever held.  With sessions that
;; reach hundreds of kilobytes that is seconds of parsing to draw a list of
;; titles.
;;
;; So: one line per session in one file, holding what a list needs -- id,
;; title, model, timestamps, counts, sizes -- and nothing a list does not.
;;
;; The index is a cache, not a record.  It is derived entirely from the
;; session files, `che-session-index-rebuild' reconstructs it from them,
;; and a reader that finds it missing or stale falls back to reading the
;; sessions.  This matters because an index that is the only copy of
;; something becomes a thing that can be lost; this one cannot be, which is
;; why it can be written cheaply and without ceremony.

;;; Code:

(require 'json)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'che-log)

(defvar che-session-directory)
(declare-function che-session-storage-root "che-session" (session))
(declare-function che-session-id "che-session" (session))
(declare-function che-session-name "che-session" (session))
(declare-function che-session-model-id "che-session" (session))
(declare-function che-session-model-name "che-session" (session))
(declare-function che-session-created-at "che-session" (session))
(declare-function che-session-updated-at "che-session" (session))
(declare-function che-session-messages "che-session" (session))
(declare-function che-message-role "che-session" (message))
(declare-function che-session-load "che-session" (id))
(declare-function che-session-list "che-session" ())
(declare-function che-session--file-name "che-session" (id))
(declare-function che-session-wire-file "che-session-wire" (id))

(defconst che-session-index-fields
  '(session_id title provider model created_at updated_at message_count
               turn_count context_bytes wire_bytes)
  "Exact fields in one disposable session index record.")

(defcustom che-session-index-enabled t
  "Whether session metadata is cached in an index file."
  :type 'boolean
  :group 'che-session)

(defun che-session-index-file ()
  "Return the session index file.

Beside the session directory rather than inside it, for the reason
`che-session-wire--directory' gives: everything ending in `.jsonl' in
that directory is offered to `che-session-load' as a session, and the
index would be offered to it by the very rebuild that reads it."
  (expand-file-name
   "index.jsonl"
   (file-name-directory
    (directory-file-name
     (if (boundp 'che-session-directory)
         (symbol-value 'che-session-directory)
       (expand-file-name "~/.che/sessions/"))))))

(defun che-session-index--seconds (time)
  "Return TIME as whole seconds since the epoch, or nil."
  (and time (ignore-errors (floor (float-time time)))))

(defun che-session-index--file-size (file)
  "Return the size of FILE, or 0 if it is not there."
  (if (and file (file-exists-p file))
      (file-attribute-size (file-attributes file))
    0))

(defun che-session-index-entry (session)
  "Return the index record for SESSION.

Turn count rather than message count, because a turn is what a reader
  counts when judging how much a session holds: one turn is one thing the
user asked, however many messages it took to answer."
  (let ((messages (che-session-messages session))
        (che-session-directory (or (che-session-storage-root session)
                                   che-session-directory)))
    (list (cons 'session_id (che-session-id session))
          (cons 'title (or (che-session-name session) ""))
          (cons 'provider (format "%s" (or (che-session-model-id session) "")))
          (cons 'model (or (che-session-model-name session) ""))
          (cons 'created_at (che-session-index--seconds
                             (che-session-created-at session)))
          (cons 'updated_at (che-session-index--seconds
                             (che-session-updated-at session)))
          (cons 'message_count (length messages))
          (cons 'turn_count
                (cl-count-if (lambda (message)
                               (eq (che-message-role message) :user))
                             messages))
          (cons 'context_bytes
                (che-session-index--file-size
                 (che-session--file-name (che-session-id session))))
          (cons 'wire_bytes
                (che-session-index--file-size
                 (che-session-wire-file (che-session-id session)))))))

(defun che-session-index--entry-valid-p (entry)
  "Return non-nil when ENTRY has the sole current index shape."
  (and (proper-list-p entry)
       (= (length entry) (length che-session-index-fields))
       (seq-every-p
        (lambda (field) (assq field entry)) che-session-index-fields)
       (seq-every-p
        (lambda (field)
          (stringp (alist-get field entry)))
        '(session_id title provider model))
       (not (string-empty-p (alist-get 'session_id entry)))
       (seq-every-p
        (lambda (field)
          (let ((value (alist-get field entry)))
            (and (integerp value) (>= value 0))))
        '(created_at updated_at message_count turn_count context_bytes
                     wire_bytes))))

(defun che-session-index-read ()
  "Return index records, newest first, skipping lines that do not parse.

Later records win for the same session: the file is append-only, so an
updated session appears again rather than in place."
  (let ((file (che-session-index-file))
        (by-id (make-hash-table :test 'equal))
        (order nil))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (not (eobp))
          (let ((line (buffer-substring-no-properties
                       (line-beginning-position) (line-end-position))))
            (unless (string-empty-p line)
              (when-let* ((record (condition-case nil
                                      (let ((json-object-type 'alist)
                                            (json-array-type 'list)
                                            (json-key-type 'symbol))
                                        (json-read-from-string line))
                                    (error nil)))
                          ((che-session-index--entry-valid-p record))
                          (id (alist-get 'session_id record)))
                (unless (gethash id by-id) (push id order))
                (puthash id record by-id))))
          (forward-line 1))))
    (sort (mapcar (lambda (id) (gethash id by-id)) (nreverse order))
          (lambda (a b) (> (or (alist-get 'updated_at a) 0)
                           (or (alist-get 'updated_at b) 0))))))

(defvar che-session-index--written (make-hash-table :test 'equal)
  "Index path and Session id to the last confirmed written summary.")

(defun che-session-index--summary (entry)
  "Return the part of ENTRY a session list actually shows.

Message count and timestamps are left out on purpose.  A save happens per
message, so keying on them would write an index line per message of every
turn; keying on what a list displays writes one per turn, which is the
granularity at which the list changes."
  (list (alist-get 'title entry)
        (alist-get 'provider entry)
        (alist-get 'model entry)
        (alist-get 'turn_count entry)))

(defun che-session-index-update (session)
  "Append SESSION's current metadata to the index, if it has changed.

Appended rather than rewritten in place: rewriting means holding the
whole index to change one line, and the index is compacted when it is
rebuilt, which happens often enough that duplicate lines never accumulate
into a cost."
  (when (and che-session-index-enabled session)
    (condition-case err
        (let* ((che-session-directory (or (che-session-storage-root session)
                                         che-session-directory))
               (entry (che-session-index-entry session))
               (id (alist-get 'session_id entry))
               (key (cons (che-session-index-file) id))
               (summary (che-session-index--summary entry)))
          (if (equal summary (gethash key che-session-index--written))
              t
            (when (che-session-index--append entry)
              (puthash key summary che-session-index--written)
              t)))
      (error
       (che-log "[INDEX] Could not update: %s" (error-message-string err))
       nil))))

(defun che-session-index--append (entry)
  "Append ENTRY to the index file."
  (let ((file (che-session-index-file))
        (coding-system-for-write 'utf-8))
    (unless (file-directory-p (file-name-directory file))
      (make-directory (file-name-directory file) t))
    (write-region (concat (json-encode entry) "\n") nil file t 'silent)
    t))

(defun che-session-index-rebuild ()
  "Rebuild the index from the session files and return how many it found.

The reason the index may be treated as disposable."
  (let ((sessions (che-session-list))
        (file (che-session-index-file)))
    (unless (file-directory-p (file-name-directory file))
      (make-directory (file-name-directory file) t))
    (with-temp-file file
      (dolist (session sessions)
        (insert (json-encode (che-session-index-entry session)) "\n")))
    (clrhash che-session-index--written)
    (length sessions)))

;;;###autoload
(defun che-session-index-install ()
  "Keep the session index current as sessions are saved."
  (add-hook 'che-session-after-save-functions #'che-session-index-update))

(provide 'che-session-index)
;;; che-session-index.el ends here
