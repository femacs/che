;;; che-session-publication-capture.el --- Bounded private publication capture -*- lexical-binding: t -*-
;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/
;; Data capture only. Neither readiness nor matches grants publication authority.
(require 'cl-lib)
(require 'che-session)

(cl-defstruct (che-session-publication-capture (:constructor che-session-publication-capture--create))
  work check snapshot ready closed (active (make-hash-table :test #'eq))
  strings string-tail (string-count 0) (string-unique-count 0)
  (string-map (make-hash-table :test #'eq)) originals copies hashes hash-tail (hash-count 0)
  hash-vector hash-bytes (nodes 0) (string-bytes 0)
  (node-limit 2000000) (string-limit (* 64 1024 1024)))

(defun che-session-publication-capture--root (session)
  "Read SESSION's persistent fields without copying historical collections."
  (unless (che-session-p session) (error "Invalid publication source"))
  (let ((root (copy-che-session session)) (config (che-session-tool-config session))
        (count 0) head tail)
    ;; The current tool-config vocabulary has six durable keys and one transient
    ;; advertised menu. Only the menu is excluded; refuse unbounded malformed lists.
    (while config
      (unless (and (consp config) (consp (cdr config)) (< (cl-incf count) 8))
        (error "Invalid publication tool configuration"))
      (unless (eq (car config) :advertised-tools)
        (let ((cell (list (car config) (cadr config))))
          (if tail (setcdr tail cell) (setq head cell)) (setq tail (cdr cell))))
      (setq config (cddr config)))
    (setf (che-session-tool-config root) head
          (che-session-prompt-stack root) nil (che-session-context-window root) nil
          (che-session-recovery-state root) nil (che-session-authorizations root) nil
          (che-session-storage-root root) nil
          (che-session-result-values root) nil)
    root))

(defun che-session-publication-capture-create (session)
  "Prepare private capture of canonical SESSION; no registry or I/O effects."
  (che-session-publication-capture-create-value
   (che-session-publication-capture--root session)))

(defun che-session-publication-capture-create-value (value)
  "Prepare bounded private capture of canonical VALUE without normalization.
Unlike Session capture this excludes no fields. The owning publisher retains
the original root and rechecks it before using the independent snapshot.
Readiness alone grants no storage, publication or continuation authority."
  (che-session-publication-capture--create
   :work (list (vector 'visit value nil nil nil 0))))

(defun che-session-publication-capture-close (capture)
  "Revoke CAPTURE and drop all private capture/check data."
  (setf (che-session-publication-capture-closed capture) t
        (che-session-publication-capture-ready capture) nil
        (che-session-publication-capture-work capture) nil
        (che-session-publication-capture-check capture) nil
        (che-session-publication-capture-snapshot capture) nil
        (che-session-publication-capture-strings capture) nil
        (che-session-publication-capture-string-tail capture) nil
        (che-session-publication-capture-string-map capture) nil
        (che-session-publication-capture-originals capture) nil
        (che-session-publication-capture-copies capture) nil
        (che-session-publication-capture-hashes capture) nil
        (che-session-publication-capture-hash-tail capture) nil
        (che-session-publication-capture-hash-vector capture) nil
        (che-session-publication-capture-hash-bytes capture) nil
        (che-session-publication-capture-active capture) (make-hash-table :test #'eq)))

(defun che-session-publication-capture--deliver (capture check snapshot left right slot)
  "Privately attach CHECK/SNAPSHOT under LEFT/RIGHT at SLOT."
  (if left
      (if (eq slot 'car)
          (progn (setcar left check) (setcar right snapshot))
        (if (eq slot 'cdr)
            (progn (setcdr left check) (setcdr right snapshot))
          (aset left slot check) (aset right slot snapshot)))
    (setf (che-session-publication-capture-check capture) check
          (che-session-publication-capture-snapshot capture) snapshot)))

(defun che-session-publication-capture--advance (capture)
  "Advance one private node or retained string/hash reference."
  (let* ((frame (pop (che-session-publication-capture-work capture))) (kind (aref frame 0)))
    (pcase kind
      ('finish
       (remhash (aref frame 1) (che-session-publication-capture-active capture))
       (che-session-publication-capture--deliver
        capture (aref frame 2) (aref frame 3) (aref frame 4) (aref frame 5) (aref frame 6)))
      ('sequence
       (let ((index (aref frame 4)) (source (aref frame 1)))
         (when (< index (length source))
           (aset frame 4 (1+ index))
           (push frame (che-session-publication-capture-work capture))
           (push (vector 'visit (aref source index) (aref frame 2) (aref frame 3)
                         index (1+ (aref frame 5)))
                 (che-session-publication-capture-work capture)))))
      ('references
       (let ((items (aref frame 1)) (index (aref frame 2)))
         (if items
             (progn
               (if (eq (aref frame 3) 'strings)
                   (progn
                     (aset (che-session-publication-capture-originals capture) index (caar items))
                     (aset (che-session-publication-capture-copies capture) index (cdar items)))
                 (aset (che-session-publication-capture-hash-vector capture) index (car items)))
               (aset frame 1 (cdr items)) (aset frame 2 (1+ index))
               (push frame (che-session-publication-capture-work capture)))
           nil)))
      ('visit
       (when (> (cl-incf (che-session-publication-capture-nodes capture))
                (che-session-publication-capture-node-limit capture)) (error "Capture node quota"))
       (let ((source (aref frame 1)) (left (aref frame 2)) (right (aref frame 3))
             (slot (aref frame 4)) (depth (aref frame 5)))
         (when (> depth 512) (error "Capture depth quota"))
         (cond
          ((stringp source)
           (let ((bytes (string-bytes source)))
             (unless (and (<= bytes (* 1024 1024))
                          (<= (cl-incf (che-session-publication-capture-string-bytes capture) bytes)
                              (che-session-publication-capture-string-limit capture)))
               (error "Capture string quota")))
           (when (>= (che-session-publication-capture-string-count capture)
                     (che-session-publication-capture-node-limit capture))
             (error "Capture string reference node quota"))
           ;; Charge quotas per occurrence, even when aliasing saves allocation.
           (cl-incf (che-session-publication-capture-string-count capture))
           (let* ((map (che-session-publication-capture-string-map capture))
                  (large (>= (length source) 1024))
                  (copy (and large (gethash source map))))
             (if copy
                 ;; A shared source may have changed between bounded slices.
                 (unless (equal source copy) (error "Shared capture string changed"))
               (setq copy (copy-sequence source))
               (when large (puthash source copy map))
               (let ((cell (list (cons source copy))))
                 (if (che-session-publication-capture-string-tail capture)
                     (setcdr (che-session-publication-capture-string-tail capture) cell)
                   (setf (che-session-publication-capture-strings capture) cell))
                 (setf (che-session-publication-capture-string-tail capture) cell)
                 (cl-incf (che-session-publication-capture-string-unique-count capture))))
             (che-session-publication-capture--deliver capture source copy left right slot)))
          ((hash-table-p source)
           ;; Canonical decoded Session data uses alists for nonempty objects.
           ;; Unknown producer representations require separate normalization proof.
           (unless (and (= (hash-table-count source) 0)
                        (<= (cl-incf (che-session-publication-capture-hash-count capture)) 65536))
             (error "Unnormalized capture object"))
           (let ((cell (list source)))
             (if (che-session-publication-capture-hash-tail capture)
                 (setcdr (che-session-publication-capture-hash-tail capture) cell)
               (setf (che-session-publication-capture-hashes capture) cell))
             (setf (che-session-publication-capture-hash-tail capture) cell))
           (che-session-publication-capture--deliver
            capture source (make-hash-table :test #'equal) left right slot))
          ((or (consp source) (vectorp source) (recordp source))
           (when (gethash source (che-session-publication-capture-active capture)) (error "Cyclic capture source"))
           (when (and (not (consp source)) (> (length source) 65536))
             (error "Capture array quota"))
           (puthash source t (che-session-publication-capture-active capture))
           (let ((check (if (consp source) (cons nil nil) (copy-sequence source)))
                 (snapshot (if (consp source) (cons nil nil) (copy-sequence source))))
             (push (vector 'finish source check snapshot left right slot)
                   (che-session-publication-capture-work capture))
             (if (consp source)
                 (progn
                   (push (vector 'visit (cdr source) check snapshot 'cdr depth)
                         (che-session-publication-capture-work capture))
                   (push (vector 'visit (car source) check snapshot 'car (1+ depth))
                         (che-session-publication-capture-work capture)))
               (push (vector 'sequence source check snapshot 0 depth)
                     (che-session-publication-capture-work capture)))))
          ((or (numberp source) (symbolp source))
           (che-session-publication-capture--deliver capture source source left right slot))
          (t (error "Unsupported capture value")))))
      (_ (error "Invalid capture work")))))

(defun che-session-publication-capture-step (capture &optional nodes seconds)
  "Advance at most NODES/default64 under soft SECONDS/default2ms.
Readiness is data capture only; serialized predecessor verification is separate."
  (condition-case nil
      (let ((limit (or nodes 64)) (budget (or seconds 0.002)) (start (float-time)) (count 0))
        (unless (and (not (che-session-publication-capture-closed capture))
                     (integerp limit) (<= 1 limit 64) (numberp budget) (> budget 0))
          (error "Invalid capture budget or state"))
        (while (and (che-session-publication-capture-work capture) (< count limit)
                    (< (- (float-time) start) budget))
          (che-session-publication-capture--advance capture) (cl-incf count))
        (when (and (null (che-session-publication-capture-work capture))
                   (not (che-session-publication-capture-ready capture)))
          (if (null (che-session-publication-capture-originals capture))
              (progn
                (setf (che-session-publication-capture-originals capture)
                      (make-vector (che-session-publication-capture-string-unique-count capture) nil)
                      (che-session-publication-capture-copies capture)
                      (make-vector (che-session-publication-capture-string-unique-count capture) nil)
                      (che-session-publication-capture-hash-vector capture)
                      (make-vector (che-session-publication-capture-hash-count capture) nil))
                (push (vector 'references (che-session-publication-capture-hashes capture) 0 'hashes)
                      (che-session-publication-capture-work capture))
                (push (vector 'references (che-session-publication-capture-strings capture) 0 'strings)
                      (che-session-publication-capture-work capture)))
            (setf (che-session-publication-capture-hash-bytes capture)
                  ;; All captured object leaves were empty, so expected bytes cannot
                  ;; be changed by late writes to the original hash tables.
                  (json-serialize (make-vector (che-session-publication-capture-hash-count capture)
                                               (make-hash-table :test #'equal)))
                  (che-session-publication-capture-string-map capture) nil
                  (che-session-publication-capture-ready capture) t)))
        (che-session-publication-capture-ready capture))
    (error (che-session-publication-capture-close capture) (error "Publication capture refused"))))

(defun che-session-publication-capture-matches-p (capture session)
  "Check SESSION against captured structure/string bytes/empty-object contents.
This synchronous diagnostic is not serialized CAS or permission to publish.
Its native whole-graph/cohort latency still requires workload acceptance."
  (condition-case nil
      (che-session-publication-capture-matches-value-p
       capture (che-session-publication-capture--root session))
    (error nil)))

(defun che-session-publication-capture-matches-value-p (capture value)
  "Recheck VALUE against CAPTURE including in-place string/object mutations.
The owner must supply its current authoritative root, not the captured root.
This synchronous structural check is not serialized comparison or authority."
  (condition-case nil
      (and (che-session-publication-capture-ready capture)
           (not (che-session-publication-capture-closed capture))
           (equal value (che-session-publication-capture-check capture))
           (equal (che-session-publication-capture-originals capture)
                  (che-session-publication-capture-copies capture))
           (equal (json-serialize (che-session-publication-capture-hash-vector capture))
                  (che-session-publication-capture-hash-bytes capture)))
    (error nil)))

(provide 'che-session-publication-capture)
;;; che-session-publication-capture.el ends here
