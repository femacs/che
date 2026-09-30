;;; che-changed-files.el --- Session-attributed changed files -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; This module stores successful file-change contributions on their owning
;; session and derives the current changed-file projection from those facts.
;; It never scans a repository or asks the filesystem what should be attributed
;; to a conversation.  Checkpoint completion and rollback are the writers.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'che-event)
(require 'che-session)

(defconst che-changed-files-ui-limit 50
  "Maximum changed-file entries returned to one UI projection.")

(defconst che-changed-files-contribution-fields
  '(id path canonicalPath operation turnId evidenceId updatedAt renameFrom)
  "Exact persisted fields for one changed-file contribution.")

(defconst che-changed-files-entry-fields
  '(id path canonicalPath operation firstTurn lastTurn latestEvidenceId
       revision updatedAt renameHistory)
  "Exact persisted fields for one derived changed-file entry.")

(defconst che-changed-files-ledger-fields
  '(revision contributions entries)
  "Exact persisted fields for one changed-file ledger.")

(define-error 'che-changed-files-error "Invalid changed-file ledger")

(cl-defstruct
    (che-changed-file-contribution
     (:constructor che-changed-file-contribution-create-record))
  "One successful checkpoint-owned file effect."
  id path canonical-path operation turn-id evidence-id
  updated-at rename-from)

(cl-defstruct
    (che-changed-file-entry
     (:constructor che-changed-file-entry-create-record))
  "One current file effect derived from successful contributions."
  id path canonical-path operation first-turn last-turn
  latest-evidence-id revision updated-at rename-history)

(cl-defstruct
    (che-changed-file-ledger
     (:constructor che-changed-file-ledger-create-record))
  "Durable per-session contributions and their indexed projection."
  revision contributions entries)

(defvar che-changed-files--registry (make-hash-table :test 'equal)
  "Latest decoded ledger by session ID.")

(defun che-changed-files--timestamp-ms ()
  "Return the current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-changed-files--operation (value)
  "Return the supported operation symbol for VALUE."
  (let ((operation
         (cond
          ((memq value '(added modified deleted renamed)) value)
          ((stringp value)
           (seq-find (lambda (candidate)
                       (equal value (symbol-name candidate)))
                     '(added modified deleted renamed))))))
    (unless (memq operation '(added modified deleted renamed))
      (signal 'che-changed-files-error (list "Invalid operation" value)))
    operation))

(defun che-changed-files--validate-fields (data expected label)
  "Require DATA to contain each EXPECTED field exactly once for LABEL."
  (unless (and (listp data)
               data
               (seq-every-p #'consp data))
    (signal 'che-changed-files-error (list label "not an object")))
  (let ((actual (mapcar (lambda (entry) (format "%s" (car entry))) data))
        (required (mapcar #'symbol-name expected)))
    (unless (= (length actual) (length required))
      (signal 'che-changed-files-error (list label "wrong field count")))
    (dolist (field actual)
      (unless (member field required)
        (signal 'che-changed-files-error
                (list label "unknown field" field))))
    (dolist (field required)
      (unless (= 1 (cl-count field actual :test #'equal))
        (signal 'che-changed-files-error
                (list label "field must occur exactly once" field)))))
  data)

(defun che-changed-files--nonempty-string-p (value)
  "Return non-nil when VALUE is a nonempty string."
  (and (stringp value) (not (string-empty-p value))))

(defun che-changed-files--stable-id (prefix &rest parts)
  "Return a stable ID beginning with PREFIX for PARTS."
  (format "%s-%s" prefix
          (substring
           (secure-hash 'sha256 (mapconcat (lambda (part) (format "%s" part))
                                            parts "\0"))
           0 24)))

(defun che-changed-files--validate-contribution (contribution)
  "Return CONTRIBUTION after strict current-schema validation."
  (unless (che-changed-file-contribution-p contribution)
    (signal 'che-changed-files-error (list "Not a contribution" contribution)))
  (dolist (value (list (che-changed-file-contribution-id contribution)
                       (che-changed-file-contribution-path contribution)
                       (che-changed-file-contribution-canonical-path contribution)
                       (che-changed-file-contribution-evidence-id contribution)))
    (unless (che-changed-files--nonempty-string-p value)
      (signal 'che-changed-files-error
              (list "Contribution requires nonempty string fields"))))
  (unless (file-name-absolute-p
           (che-changed-file-contribution-canonical-path contribution))
    (signal 'che-changed-files-error
            (list "Canonical path must be absolute"
                  (che-changed-file-contribution-canonical-path contribution))))
  (setf (che-changed-file-contribution-operation contribution)
        (che-changed-files--operation
         (che-changed-file-contribution-operation contribution)))
  (unless (and (integerp (che-changed-file-contribution-updated-at contribution))
               (>= (che-changed-file-contribution-updated-at contribution) 0))
    (signal 'che-changed-files-error (list "Invalid contribution timestamp")))
  contribution)

(defun che-changed-files--validate-entry (entry)
  "Return derived ENTRY after strict current-schema validation."
  (unless (che-changed-file-entry-p entry)
    (signal 'che-changed-files-error (list "Not a changed-file entry" entry)))
  (dolist (value (list (che-changed-file-entry-id entry)
                       (che-changed-file-entry-path entry)
                       (che-changed-file-entry-canonical-path entry)
                       (che-changed-file-entry-latest-evidence-id entry)))
    (unless (che-changed-files--nonempty-string-p value)
      (signal 'che-changed-files-error
              (list "Changed-file entry requires nonempty string fields"))))
  (setf (che-changed-file-entry-operation entry)
        (che-changed-files--operation (che-changed-file-entry-operation entry)))
  (unless (and (integerp (che-changed-file-entry-revision entry))
               (>= (che-changed-file-entry-revision entry) 0)
               (integerp (che-changed-file-entry-updated-at entry))
               (>= (che-changed-file-entry-updated-at entry) 0))
    (signal 'che-changed-files-error
            (list "Invalid changed-file entry counters")))
  entry)

(defun che-changed-files--empty-ledger ()
  "Return an empty current-schema ledger."
  (che-changed-file-ledger-create-record
   :revision 0 :contributions nil :entries nil))

(defun che-changed-files--contribution-to-json (contribution)
  "Return JSON-friendly data for CONTRIBUTION."
  (setq contribution
        (che-changed-files--validate-contribution contribution))
  `((id . ,(che-changed-file-contribution-id contribution))
    (path . ,(che-changed-file-contribution-path contribution))
    (canonicalPath . ,(che-changed-file-contribution-canonical-path contribution))
    (operation . ,(symbol-name
                    (che-changed-file-contribution-operation contribution)))
    (turnId . ,(che-changed-file-contribution-turn-id contribution))
    (evidenceId . ,(che-changed-file-contribution-evidence-id contribution))
    (updatedAt . ,(che-changed-file-contribution-updated-at contribution))
    (renameFrom . ,(che-changed-file-contribution-rename-from contribution))))

(defun che-changed-files--contribution-from-json (data)
  "Decode current-schema contribution DATA."
  (che-changed-files--validate-fields
   data che-changed-files-contribution-fields "changed-file contribution")
  (che-changed-files--validate-contribution
   (che-changed-file-contribution-create-record
    :id (alist-get 'id data)
    :path (alist-get 'path data)
    :canonical-path (alist-get 'canonicalPath data)
    :operation (alist-get 'operation data)
    :turn-id (alist-get 'turnId data)
    :evidence-id (alist-get 'evidenceId data)
    :updated-at (or (alist-get 'updatedAt data) 0)
    :rename-from (alist-get 'renameFrom data))))

(defun che-changed-files--entry-to-json (entry)
  "Return JSON-friendly data for derived ENTRY."
  (setq entry (che-changed-files--validate-entry entry))
  `((id . ,(che-changed-file-entry-id entry))
    (path . ,(che-changed-file-entry-path entry))
    (canonicalPath . ,(che-changed-file-entry-canonical-path entry))
    (operation . ,(symbol-name (che-changed-file-entry-operation entry)))
    (firstTurn . ,(che-changed-file-entry-first-turn entry))
    (lastTurn . ,(che-changed-file-entry-last-turn entry))
    (latestEvidenceId . ,(che-changed-file-entry-latest-evidence-id entry))
    (revision . ,(che-changed-file-entry-revision entry))
    (updatedAt . ,(che-changed-file-entry-updated-at entry))
    (renameHistory . ,(vconcat
                       (che-changed-file-entry-rename-history entry)))))

(defun che-changed-files--entry-from-json (data)
  "Decode current-schema derived entry DATA."
  (che-changed-files--validate-fields
   data che-changed-files-entry-fields "changed-file entry")
  (che-changed-files--validate-entry
   (che-changed-file-entry-create-record
    :id (alist-get 'id data)
    :path (alist-get 'path data)
    :canonical-path (alist-get 'canonicalPath data)
    :operation (alist-get 'operation data)
    :first-turn (alist-get 'firstTurn data)
    :last-turn (alist-get 'lastTurn data)
    :latest-evidence-id (alist-get 'latestEvidenceId data)
    :revision (or (alist-get 'revision data) 0)
    :updated-at (or (alist-get 'updatedAt data) 0)
    :rename-history (append (alist-get 'renameHistory data) nil))))

(defun che-changed-files-ledger-to-json (ledger)
  "Return JSON-friendly data for LEDGER."
  (unless (che-changed-file-ledger-p ledger)
    (signal 'che-changed-files-error (list "Not a changed-file ledger" ledger)))
  `((revision . ,(che-changed-file-ledger-revision ledger))
    (contributions . ,(vconcat
                       (mapcar #'che-changed-files--contribution-to-json
                               (che-changed-file-ledger-contributions ledger))))
    (entries . ,(vconcat
                 (mapcar #'che-changed-files--entry-to-json
                         (che-changed-file-ledger-entries ledger))))))

(defun che-changed-files-ledger-from-json (data)
  "Decode strict current-schema ledger DATA."
  (cond
   ((che-changed-file-ledger-p data) data)
   ((listp data)
    (che-changed-files--validate-fields
     data che-changed-files-ledger-fields "changed-file ledger")
    (let ((revision (alist-get 'revision data)))
      (unless (and (integerp revision) (>= revision 0))
        (signal 'che-changed-files-error
                (list "Invalid changed-file ledger revision" revision)))
      (che-changed-file-ledger-create-record
       :revision revision
       :contributions
       (mapcar #'che-changed-files--contribution-from-json
               (append (alist-get 'contributions data) nil))
       :entries
       (mapcar #'che-changed-files--entry-from-json
               (append (alist-get 'entries data) nil)))))
   (t
    (signal 'che-changed-files-error
            (list "Unsupported changed-file ledger representation" data)))))

(defun che-changed-files-current (session)
  "Return SESSION's current changed-file ledger without scanning files."
  (unless (che-session-p session)
    (signal 'che-changed-files-error (list "Invalid session" session)))
  (let ((session-id (che-session-id session)))
    (or (gethash session-id che-changed-files--registry)
        (let* ((stored (che-session-metadata-get session 'changed-file-ledger))
               (ledger (if stored
                           (che-changed-files-ledger-from-json stored)
                         (che-changed-files--empty-ledger))))
          (puthash session-id ledger che-changed-files--registry)
          ledger))))

(defun che-changed-files--new-entry (contribution revision)
  "Create one derived entry from CONTRIBUTION at REVISION."
  (che-changed-file-entry-create-record
   :id (che-changed-file-contribution-id contribution)
   :path (che-changed-file-contribution-path contribution)
   :canonical-path (che-changed-file-contribution-canonical-path contribution)
   :operation (che-changed-file-contribution-operation contribution)
   :first-turn (che-changed-file-contribution-turn-id contribution)
   :last-turn (che-changed-file-contribution-turn-id contribution)
   :latest-evidence-id
   (che-changed-file-contribution-evidence-id contribution)
   :revision revision
   :updated-at (che-changed-file-contribution-updated-at contribution)
   :rename-history
   (when (che-changed-file-contribution-rename-from contribution)
     (list (che-changed-file-contribution-rename-from contribution)))))

(defun che-changed-files--next-operation (old new)
  "Return net operation after OLD is followed by NEW, or nil for no effect."
  (pcase (cons old new)
    (`(added . deleted) nil)
    (`(added . ,_) 'added)
    (`(deleted . added) 'modified)
    (`(deleted . modified) 'modified)
    (`(renamed . modified) 'renamed)
    (`(renamed . added) 'renamed)
    (`(,old-operation . ,new-operation)
     (or new-operation old-operation))))

(defun che-changed-files--apply-contribution (table contribution revision)
  "Apply CONTRIBUTION to projection TABLE at REVISION."
  (let* ((path (che-changed-file-contribution-path contribution))
         (operation (che-changed-file-contribution-operation contribution))
         (rename-from (che-changed-file-contribution-rename-from contribution)))
    (if (eq operation 'renamed)
        (let* ((source (and rename-from (gethash rename-from table)))
               (target (gethash path table))
               (entry (or source target
                          (che-changed-files--new-entry contribution revision)))
               (history (delete-dups
                         (append (che-changed-file-entry-rename-history entry)
                                 (and rename-from (list rename-from))))))
          (when rename-from (remhash rename-from table))
          (setf (che-changed-file-entry-path entry) path
                (che-changed-file-entry-canonical-path entry)
                (che-changed-file-contribution-canonical-path contribution)
                (che-changed-file-entry-operation entry)
                (if (and source
                         (eq (che-changed-file-entry-operation source) 'added))
                    'added
                  'renamed)
                (che-changed-file-entry-last-turn entry)
                (che-changed-file-contribution-turn-id contribution)
                (che-changed-file-entry-latest-evidence-id entry)
                (che-changed-file-contribution-evidence-id contribution)
                (che-changed-file-entry-revision entry) revision
                (che-changed-file-entry-updated-at entry)
                (che-changed-file-contribution-updated-at contribution)
                (che-changed-file-entry-rename-history entry) history)
          (puthash path entry table))
      (let ((entry (gethash path table)))
        (if (not entry)
            (puthash path (che-changed-files--new-entry contribution revision)
                     table)
          (let ((next (che-changed-files--next-operation
                       (che-changed-file-entry-operation entry) operation)))
            (if (not next)
                (remhash path table)
              (setf (che-changed-file-entry-operation entry) next
                    (che-changed-file-entry-canonical-path entry)
                    (che-changed-file-contribution-canonical-path contribution)
                    (che-changed-file-entry-last-turn entry)
                    (che-changed-file-contribution-turn-id contribution)
                    (che-changed-file-entry-latest-evidence-id entry)
                    (che-changed-file-contribution-evidence-id contribution)
                    (che-changed-file-entry-revision entry) revision
                    (che-changed-file-entry-updated-at entry)
                    (che-changed-file-contribution-updated-at contribution)))))))))

(defun che-changed-files--derive-entries (contributions revision)
  "Derive current entries from CONTRIBUTIONS at ledger REVISION."
  (let ((table (make-hash-table :test 'equal)))
    ;; The persisted contribution sequence is the execution order.  A
    ;; millisecond timestamp is metadata, not an ordering key: two successful
    ;; writes can share one and a hash-derived ID must never reverse them.
    (dolist (contribution contributions)
      (che-changed-files--apply-contribution table contribution revision))
    (let (entries)
      (maphash (lambda (_path entry)
                 (push (che-changed-files--validate-entry entry) entries))
               table)
      (sort entries
            (lambda (left right)
              (string< (che-changed-file-entry-path left)
                       (che-changed-file-entry-path right)))))))

(defun che-changed-files--contribution-from-fact (evidence-id fact)
  "Create one contribution for EVIDENCE-ID from FACT plist."
  (let* ((path (plist-get fact :path))
         (canonical-path (plist-get fact :canonical-path))
         (operation (che-changed-files--operation (plist-get fact :operation)))
         (turn-id (plist-get fact :turn-id))
         (updated-at (or (plist-get fact :updated-at)
                         (che-changed-files--timestamp-ms)))
         (rename-from (plist-get fact :rename-from)))
    (che-changed-files--validate-contribution
    (che-changed-file-contribution-create-record
      :id (che-changed-files--stable-id
           "change" evidence-id path operation rename-from)
      :path path :canonical-path canonical-path :operation operation
      :turn-id turn-id :evidence-id evidence-id :updated-at updated-at
      :rename-from rename-from))))

(defun che-changed-files--persist (session ledger event-type evidence-id)
  "Persist LEDGER for SESSION and emit EVENT-TYPE for EVIDENCE-ID."
  (let ((session-id (che-session-id session)))
    (puthash session-id ledger che-changed-files--registry)
    (che-session-metadata-set
     session 'changed-file-ledger (che-changed-files-ledger-to-json ledger))
    (che-session-save-state session)
    (che-event-emit
     event-type :session-id session-id :source 'changed-files
     :payload
     `((revision . ,(che-changed-file-ledger-revision ledger))
       (file_count . ,(length (che-changed-file-ledger-entries ledger)))
       (evidence_id . ,evidence-id)))
    ledger))

(defun che-changed-files-record-success
    (session evidence-id facts replace-paths)
  "Record successful FACTS for EVIDENCE-ID on SESSION.

REPLACE-PATHS names paths touched by the successful operation.  Existing
contributions for the same evidence and paths are replaced, which lets repeated
writes in one checkpoint converge to their latest post-state."
  (unless (che-changed-files--nonempty-string-p evidence-id)
    (signal 'che-changed-files-error (list "Missing evidence ID")))
  (let* ((ledger (che-changed-files-current session))
         (old (che-changed-file-ledger-contributions ledger))
         (kept
          (seq-remove
           (lambda (contribution)
             (and (equal evidence-id
                         (che-changed-file-contribution-evidence-id contribution))
                  (or (member (che-changed-file-contribution-path contribution)
                              replace-paths)
                      (member
                       (che-changed-file-contribution-rename-from contribution)
                       replace-paths))))
           old))
         (added (mapcar (lambda (fact)
                          (che-changed-files--contribution-from-fact
                           evidence-id fact))
                        facts))
         (revision (1+ (che-changed-file-ledger-revision ledger)))
         (contributions (append kept added))
         (next
          (che-changed-file-ledger-create-record
           :revision revision
           :contributions contributions
           :entries (che-changed-files--derive-entries contributions revision))))
    (che-changed-files--persist
     session next 'changed-files-updated evidence-id)))

(defun che-changed-files-rollback-evidence (session evidence-id)
  "Remove EVIDENCE-ID effects from SESSION and rebuild its projection."
  (let* ((ledger (che-changed-files-current session))
         (old (che-changed-file-ledger-contributions ledger))
         (contributions
          (seq-remove
           (lambda (contribution)
             (equal evidence-id
                    (che-changed-file-contribution-evidence-id contribution)))
           old)))
    (if (= (length old) (length contributions))
        ledger
      (let* ((revision (1+ (che-changed-file-ledger-revision ledger)))
             (next
              (che-changed-file-ledger-create-record
               :revision revision :contributions contributions
               :entries
               (che-changed-files--derive-entries contributions revision))))
        (che-changed-files--persist
         session next 'changed-files-rolled-back evidence-id)))))

(defun che-changed-files-ui-projection (session)
  "Return a bounded indexed changed-file projection for SESSION."
  (let* ((ledger (che-changed-files-current session))
         (entries (che-changed-file-ledger-entries ledger))
         (shown (seq-take entries che-changed-files-ui-limit)))
    (when entries
      (list :revision (che-changed-file-ledger-revision ledger)
            :count (length entries)
            :entries shown
            :omitted (- (length entries) (length shown))))))

(provide 'che-changed-files)
;;; che-changed-files.el ends here
