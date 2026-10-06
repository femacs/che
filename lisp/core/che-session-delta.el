;;; che-session-delta.el --- Exact nested metadata reuse -*- lexical-binding: t -*-
(require 'cl-lib)
(require 'seq)

(defun che-session-delta--object-p (value)
  "Whether VALUE is a JSON object in the sealed producer representation."
  (or (hash-table-p value)
      (and (consp value)
           (cl-every (lambda (x) (and (consp x) (or (symbolp (car x)) (stringp (car x))))) value))))

(defun che-session-delta--members (value)
  "Return ordered string-keyed members of producer VALUE."
  (if (hash-table-p value)
      (let (members) (maphash (lambda (k v) (push (cons k v) members)) value) (nreverse members))
    (mapcar (lambda (x) (cons (if (symbolp (car x)) (symbol-name (car x)) (car x)) (cdr x))) value)))

(defun che-session-delta-build (value previous &optional depth)
  "Describe VALUE by exact same-path reuse from privately sealed PREVIOUS."
  (setq depth (or depth 0))
  (when (> depth 64) (error "Metadata patch depth exceeded"))
  (cond
   ((equal value previous) '((kind . "reuse")))
   ((and (che-session-delta--object-p value) (che-session-delta--object-p previous))
    (let* ((old (che-session-delta--members previous))
           (next (che-session-delta--members value))
           (members
            (mapcar (lambda (member)
                      (let ((prior (assoc (car member) old)))
                        (list (cons 'name (car member))
                              (cons 'patch
                                    (if prior
                                        (che-session-delta-build (cdr member) (cdr prior) (1+ depth))
                                      (list (cons 'kind "set") (cons 'value (cdr member))))))))
                    next)))
      (if (and (equal (mapcar #'car next) (mapcar #'car old))
               (cl-every (lambda (member)
                           (equal (alist-get 'kind (alist-get 'patch member)) "reuse")) members))
          '((kind . "reuse"))
        (list (cons 'kind "object") (cons 'members (vconcat members))))))
   ((and (or (vectorp value) (consp value)) (or (vectorp previous) (consp previous))
         (not (che-session-delta--object-p value)) (not (che-session-delta--object-p previous)))
    (let* ((old (vconcat previous)) (next (vconcat value))
           (items (cl-map 'vector
                          (lambda (index)
                            (if (< index (length old))
                                (che-session-delta-build (aref next index) (aref old index) (1+ depth))
                              (list (cons 'kind "set") (cons 'value (aref next index)))))
                          (number-sequence 0 (1- (length next))))))
      (if (and (= (length old) (length next))
               (seq-every-p (lambda (item) (equal (alist-get 'kind item) "reuse")) items))
          '((kind . "reuse"))
        (list (cons 'kind "array") (cons 'items items)))))
   (t (list (cons 'kind "set") (cons 'value value)))))

(defun che-session-delta--keys (raw keys)
  "Require exact KEYS in raw JSON object RAW."
  (unless (and (hash-table-p raw) (= (hash-table-count raw) (length keys))
               (cl-every (lambda (k) (not (eq (gethash k raw :absent) :absent))) keys))
    (error "Invalid metadata patch keys")))

(defun che-session-delta-expand (patch previous &optional depth)
  "Validate PATCH and reconstruct raw JSON without mutating PREVIOUS."
  (setq depth (or depth 0))
  (when (> depth 64) (error "Metadata patch depth exceeded"))
  (unless (hash-table-p patch) (error "Invalid metadata patch"))
  (pcase (gethash "kind" patch)
    ("reuse"
     (che-session-delta--keys patch '("kind"))
     (when (eq previous :absent) (error "Missing metadata reuse path")) previous)
    ("set" (che-session-delta--keys patch '("kind" "value")) (gethash "value" patch))
    ("object"
     (che-session-delta--keys patch '("kind" "members"))
     (unless (and (hash-table-p previous) (vectorp (gethash "members" patch)))
       (error "Invalid metadata object predecessor"))
     (let ((result (make-hash-table :test #'equal)))
       (seq-doseq (member (gethash "members" patch))
         (che-session-delta--keys member '("name" "patch"))
         (let ((name (gethash "name" member)))
           (unless (and (stringp name) (eq (gethash name result :absent) :absent))
             (error "Duplicate or invalid metadata patch member"))
           (puthash name (che-session-delta-expand (gethash "patch" member)
                                                   (gethash name previous :absent) (1+ depth)) result))) result))
    ("array"
     (che-session-delta--keys patch '("kind" "items"))
     (unless (and (vectorp previous) (vectorp (gethash "items" patch)))
       (error "Invalid metadata array predecessor"))
     (let* ((items (gethash "items" patch)) (result (make-vector (length items) nil)))
       (dotimes (index (length items))
         (aset result index (che-session-delta-expand (aref items index)
                                                     (if (< index (length previous)) (aref previous index) :absent)
                                                     (1+ depth)))) result))
    (_ (error "Unknown metadata patch kind"))))

(provide 'che-session-delta)
