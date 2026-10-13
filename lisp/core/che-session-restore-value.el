;;; che-session-restore-value.el --- Sliced private restoration values -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/
;; Data conversion only; no reader, timer, registry or Session authority.

(require 'cl-lib)
(require 'che-session-restore-codec)

(cl-defstruct (che-session-restore-value (:constructor che-session-restore-value--create))
  codec work root ready closed on-member (seen (make-hash-table :test #'eq)))

(defun che-session-restore-value-create (codec root &optional on-member)
  "Prepare private ROOT conversion under the still-open CODEC."
  (when (che-session-restore-codec-closed codec) (error "Restoration value revoked"))
  (unless (or (null on-member) (functionp on-member)) (error "Invalid member observer"))
  (che-session-restore-value--create :codec codec :on-member on-member
                                   :work (list (vector 'visit root nil nil))))

(defun che-session-restore-value-close (state)
  "Revoke STATE and release its unfinished private values."
  (setf (che-session-restore-value-closed state) t
        (che-session-restore-value-work state) nil
        (che-session-restore-value-root state) nil
        (che-session-restore-value-ready state) nil
        (che-session-restore-value-on-member state) nil
        (che-session-restore-value-seen state) (make-hash-table :test #'eq)))

(defun che-session-restore-value--deliver (state parent slot value)
  "Attach VALUE privately to PARENT/SLOT or STATE's complete root."
  (if (null parent)
      (setf (che-session-restore-value-root state) value
            (che-session-restore-value-ready state) t)
    (pcase (aref parent 0)
      ('array (aset (aref parent 4) slot value))
      ('object
       (setcdr slot value)
       (when (che-session-restore-value-on-member state)
         (funcall (che-session-restore-value-on-member state) (car slot) value parent)))
      (_ (error "Invalid restoration value parent")))))

(defun che-session-restore-value-context (frame key)
  "Find raw object KEY in FRAME's bounded ancestor chain without a member scan."
  (let ((cursor frame) (depth 0) value)
    (while (and cursor (not value))
      (when (> (cl-incf depth) 128) (error "Excessive restoration ancestry"))
      (when (eq (aref cursor 0) 'object)
        (setq value (gethash key (aref cursor 1))))
      (setq cursor (aref cursor 6)))
    value))

(defun che-session-restore-value--advance (state)
  "Advance one node or member of STATE without scanning a collection."
  (let* ((frame (car (che-session-restore-value-work state)))
         (kind (aref frame 0)))
    (pcase kind
      ('visit
       (pop (che-session-restore-value-work state))
       (let ((source (aref frame 1)) (parent (aref frame 2)) (slot (aref frame 3)))
         ;; Empty vectors share identity in Emacs and have no descendants.
         (when (or (hash-table-p source)
                   (and (vectorp source) (> (length source) 0)))
           (when (gethash source (che-session-restore-value-seen state))
             (error "Repeated restoration value container"))
           (puthash source t (che-session-restore-value-seen state)))
         (cond
          ((hash-table-p source)
           (let ((members (che-session-restore-codec-members
                           (che-session-restore-value-codec state) source)))
             (push (vector 'object source (cdr members) (car members) nil nil parent slot)
                   (che-session-restore-value-work state))))
          ((vectorp source)
           (unless (<= (length source)
                       (che-session-restore-codec-member-limit (che-session-restore-value-codec state)))
             (error "Excessive restoration value array"))
           (push (vector 'array source 0 (length source) (make-vector (length source) nil)
                         nil parent slot)
                 (che-session-restore-value-work state)))
          ((stringp source)
           (unless (<= (string-bytes source)
                       (che-session-restore-codec-string-limit (che-session-restore-value-codec state)))
             (error "Excessive restoration value string"))
           (che-session-restore-value--deliver state parent slot source))
          ((or (numberp source) (memq source '(nil t :json-false)))
           (che-session-restore-value--deliver state parent slot source))
          (t (error "Invalid restoration value scalar")))))
      ('array
       (let ((index (aref frame 2)))
         (if (< index (aref frame 3))
             (progn
               (cl-incf (aref frame 2))
               (push (vector 'visit (aref (aref frame 1) index) frame index)
                     (che-session-restore-value-work state)))
           (pop (che-session-restore-value-work state))
           (che-session-restore-value--deliver state (aref frame 6) (aref frame 7)
                                               (aref frame 4)))))
      ('object
       (if (> (aref frame 3) 0)
           (let* ((entries (aref frame 2)) (entry (car entries))
                  (key (car-safe entry)) (value (cdr-safe entry)))
             (unless (and (consp entries) (consp entry) (stringp key)
                          (eq value (gethash key (aref frame 1) 'absent)))
               (error "Changed restoration value object"))
             (aset frame 2 (cdr entries))
             (cl-decf (aref frame 3))
             (let* ((pair (cons (intern key) nil)) (cell (list pair)))
               (if (aref frame 5) (setcdr (aref frame 5) cell)
                 (aset frame 4 cell))
               (aset frame 5 cell)
               (push (vector 'visit value frame pair) (che-session-restore-value-work state))))
         (when (aref frame 2) (error "Excessive restoration value members"))
         (pop (che-session-restore-value-work state))
         (che-session-restore-value--deliver state (aref frame 6) (aref frame 7)
                                             (or (aref frame 4) (aref frame 1)))))
      (_ (error "Invalid restoration value work")))))

(defun che-session-restore-value-step (state &optional nodes seconds)
  "Consume at most NODES (default64) with a soft SECONDS (default2ms) budget.
Return non-nil when the private value is complete, without publishing it."
  (condition-case nil
      (let ((limit (or nodes 64)) (budget (or seconds 0.002))
            (start (float-time)) (count 0))
        (unless (and (not (che-session-restore-value-closed state))
                     (not (che-session-restore-codec-closed (che-session-restore-value-codec state)))
                     (integerp limit) (<= 1 limit 64) (numberp budget) (> budget 0))
          (error "Restoration value revoked or invalid budget"))
        (while (and (che-session-restore-value-work state) (< count limit)
                    (< (- (float-time) start) budget))
          (che-session-restore-value--advance state)
          (cl-incf count))
        (che-session-restore-value-ready state))
    (error (che-session-restore-value-close state)
           (error "Restoration value refused"))))

(defun che-session-restore-value-take (state)
  "Take STATE's private complete value once; this grants no publication authority."
  (unless (and (not (che-session-restore-value-closed state))
               (not (che-session-restore-codec-closed (che-session-restore-value-codec state)))
               (che-session-restore-value-ready state)
               (null (che-session-restore-value-work state)))
    (error "Restoration value incomplete or revoked"))
  (let ((value (che-session-restore-value-root state)))
    (che-session-restore-value-close state)
    value))

(provide 'che-session-restore-value)
;;; che-session-restore-value.el ends here
