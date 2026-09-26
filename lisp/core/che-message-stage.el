;;; che-message-stage.el --- Structured message staging -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Author: che contributors
;; Keywords: chat, message, queue

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A staged message is durable input that has not become a conversation
;; turn yet.  Its stable identity, creation order and attachments survive
;; display reordering and session serialization.  The UI is deliberately
;; kept out of this module so other chat surfaces can reuse the model.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'che-content)

(defconst che-message-stage-item-fields
  '(id originalOrder createdAt updatedAt text contentParts source)
  "Exact persisted fields for one staged message.")

(define-error 'che-message-stage-error "Invalid staged message")
(define-error 'che-message-stage-position-error
  "Invalid staged-message position"
  'che-message-stage-error)

(cl-defstruct
    (che-message-stage-item
     (:constructor che-message-stage-item-create-record))
  "One durable input item that has not opened a model turn yet."
  id original-order created-at updated-at text content-parts source)

(defun che-message-stage--validate-fields (data)
  "Require DATA to use the one exact staged-message shape."
  (unless (and (listp data) data (seq-every-p #'consp data))
    (signal 'che-message-stage-error (list "Staged message is not an object")))
  (let ((actual (mapcar (lambda (entry) (format "%s" (car entry))) data))
        (required (mapcar #'symbol-name che-message-stage-item-fields)))
    (unless (= (length actual) (length required))
      (signal 'che-message-stage-error
              (list "Staged message has wrong field count")))
    (dolist (field actual)
      (unless (member field required)
        (signal 'che-message-stage-error
                (list "Unknown staged-message field" field))))
    (dolist (field required)
      (unless (= 1 (cl-count field actual :test #'equal))
        (signal 'che-message-stage-error
                (list "Staged-message field must occur exactly once" field)))))
  data)

(defun che-message-stage-timestamp-ms ()
  "Return the current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-message-stage-new-id ()
  "Return a new staged-message identifier."
  (format "stage-%s-%06x"
          (format-time-string "%Y%m%dT%H%M%S%N" nil t)
          (random #x1000000)))

(defun che-message-stage-create (text original-order &optional content-parts source)
  "Create a staged item for TEXT at ORIGINAL-ORDER.
CONTENT-PARTS are typed attachments and SOURCE names the creating surface."
  (let ((now (che-message-stage-timestamp-ms)))
    (che-message-stage-validate
     (che-message-stage-item-create-record
      :id (che-message-stage-new-id)
      :original-order original-order
      :created-at now
      :updated-at now
      :text (or text "")
      :content-parts (che-content-parts-normalize nil content-parts)
      :source (format "%s" (or source 'che-ui))))))

(defun che-message-stage-validate (item)
  "Return ITEM after validating its durable fields."
  (unless (che-message-stage-item-p item)
    (signal 'che-message-stage-error (list "Not a staged-message item" item)))
  (unless (and (stringp (che-message-stage-item-id item))
               (not (string-empty-p (che-message-stage-item-id item))))
    (signal 'che-message-stage-error (list "Missing staged-message ID")))
  (unless (and (integerp (che-message-stage-item-original-order item))
               (> (che-message-stage-item-original-order item) 0))
    (signal 'che-message-stage-error
            (list "Original order must be a positive integer")))
  (unless (and (integerp (che-message-stage-item-created-at item))
               (>= (che-message-stage-item-created-at item) 0)
               (integerp (che-message-stage-item-updated-at item))
               (>= (che-message-stage-item-updated-at item) 0))
    (signal 'che-message-stage-error (list "Invalid staged-message timestamp")))
  (unless (stringp (che-message-stage-item-text item))
    (signal 'che-message-stage-error (list "Staged text must be a string")))
  (unless (and (stringp (che-message-stage-item-source item))
               (not (string-empty-p (che-message-stage-item-source item))))
    (signal 'che-message-stage-error (list "Staged source must be a string")))
  (setf (che-message-stage-item-content-parts item)
        (che-content-parts-normalize
         nil (che-message-stage-item-content-parts item)))
  item)

(defun che-message-stage-item-to-json (item)
  "Return JSON-friendly data for staged ITEM."
  (setq item (che-message-stage-validate item))
  `((id . ,(che-message-stage-item-id item))
    (originalOrder . ,(che-message-stage-item-original-order item))
    (createdAt . ,(che-message-stage-item-created-at item))
    (updatedAt . ,(che-message-stage-item-updated-at item))
    (text . ,(che-message-stage-item-text item))
    (contentParts . ,(mapcar #'che-content-part-to-json
                             (che-message-stage-item-content-parts item)))
    (source . ,(format "%s" (che-message-stage-item-source item)))))

(defun che-message-stage-item-from-json (data)
  "Decode current-schema DATA into a staged item."
  (cond
   ((che-message-stage-item-p data)
    (che-message-stage-validate data))
   ((listp data)
    (che-message-stage--validate-fields data)
    (che-message-stage-validate
     (che-message-stage-item-create-record
      :id (alist-get 'id data)
      :original-order (alist-get 'originalOrder data)
      :created-at (alist-get 'createdAt data)
      :updated-at (alist-get 'updatedAt data)
      :text (alist-get 'text data)
      :content-parts (mapcar #'che-content-part-from-json
                             (append (alist-get 'contentParts data) nil))
      :source (alist-get 'source data))))
   (t
    (signal 'che-message-stage-error
            (list "Unsupported staged-message representation" data)))))

(defun che-message-stage-items-from-json (stored)
  "Decode current-schema staged records from list or vector STORED."
  (mapcar #'che-message-stage-item-from-json (append stored nil)))

(defun che-message-stage-items-to-json (items)
  "Return JSON-friendly records for ITEMS."
  (mapcar #'che-message-stage-item-to-json items))

(defun che-message-stage-next-original-order (items)
  "Return the next never-reused original order after ITEMS."
  (1+ (seq-reduce
       #'max
       (mapcar #'che-message-stage-item-original-order items)
       0)))

(defun che-message-stage--position-index (items position &optional insertion)
  "Return zero-based index for one-based POSITION in ITEMS.
When INSERTION is non-nil, a position just after the last item is valid."
  (let ((limit (+ (length items) (if insertion 1 0))))
    (unless (and (integerp position) (> position 0) (<= position limit))
      (signal 'che-message-stage-position-error
              (list position (length items))))
    (1- position)))

(defun che-message-stage-edit (items position text)
  "Return ITEMS with the item at POSITION changed to TEXT."
  (let* ((copy (copy-sequence items))
         (index (che-message-stage--position-index copy position))
         (item (copy-che-message-stage-item (nth index copy))))
    (setf (che-message-stage-item-text item) text
          (che-message-stage-item-updated-at item)
          (che-message-stage-timestamp-ms))
    (setf (nth index copy) (che-message-stage-validate item))
    copy))

(defun che-message-stage-remove (items position)
  "Return (REMOVED . REMAINING) for POSITION in ITEMS."
  (let* ((index (che-message-stage--position-index items position))
         (removed (nth index items)))
    (cons removed
          (append (seq-take items index) (seq-drop items (1+ index))))))

(defun che-message-stage-move (items from-position to-position)
  "Move the item at FROM-POSITION to TO-POSITION in ITEMS."
  (che-message-stage--position-index items from-position)
  (che-message-stage--position-index items to-position)
  (let* ((removed (che-message-stage-remove items from-position))
         (item (car removed))
         (remaining (cdr removed))
         (target (1- to-position)))
    (append (seq-take remaining target)
            (list item)
            (seq-drop remaining target))))

(defun che-message-stage-texts (items)
  "Return the text projection of ITEMS."
  (mapcar #'che-message-stage-item-text items))

(defun che-message-stage-joined-text (items)
  "Return ITEMS as one provider-portable user message."
  (let ((texts (che-message-stage-texts items)))
    (if (cdr texts)
        (string-join
         (seq-map-indexed (lambda (text index)
                            (format "%d. %s" (1+ index) text))
                          texts)
         "\n\n")
      (car texts))))

(defun che-message-stage-content-parts (items)
  "Return all non-text content parts attached to ITEMS, in display order."
  (apply #'append
         (mapcar (lambda (item)
                   (copy-sequence
                    (che-message-stage-item-content-parts item)))
                 items)))

(defun che-message-stage-batch-metadata (items)
  "Return message metadata preserving the staged provenance of ITEMS."
  (list :staged-message-count (length items)
        :staged-message-ids
        (vconcat (mapcar #'che-message-stage-item-id items))
        :staged-message-original-orders
        (vconcat (mapcar #'che-message-stage-item-original-order items))
        :staged-message-created-at-ms
        (vconcat (mapcar #'che-message-stage-item-created-at items))))

(provide 'che-message-stage)
;;; che-message-stage.el ends here
