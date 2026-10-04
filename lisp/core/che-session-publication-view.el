;;; che-session-publication-view.el --- Private sliced wire projection -*- lexical-binding: t -*-
;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/
;; Data conversion only; a view is never admission or publication authority.
(require 'che-session-publication-capture)

(cl-defstruct (che-session-publication-view (:constructor che-session-publication-view--create))
  capture work records tail view ready taken closed environment (nodes 0))

(defun che-session-publication-view--environment ()
  "Return the bounded timestamp formatting environment observation."
  (let ((zone (getenv "TZ")) (locale system-time-locale) (offset (current-time-zone)))
    (dolist (value (list zone locale (cadr offset)))
      (unless (or (null value) (and (stringp value) (<= (length value) 4096)))
        (error "Invalid timestamp environment")))
    (list (and zone (copy-sequence zone)) (and locale (copy-sequence locale))
          (list (car offset) (copy-sequence (cadr offset))))))

(defun che-session-publication-view-create (capture)
  "Convert ready private CAPTURE without accessing registries or performing I/O.
The captured graph must remain immutable while this operation is live."
  (unless (and (che-session-publication-capture-p capture)
               (che-session-publication-capture-ready capture)
               (not (che-session-publication-capture-closed capture)))
    (error "Publication view requires ready private capture"))
  (che-session-publication-view--create
   :capture capture :environment (che-session-publication-view--environment)
   :work (list (vector 'root (che-session-publication-capture-snapshot capture)))))

(defun che-session-publication-view-close (cursor)
  "Revoke CURSOR; retain no private output or source references."
  (setf (che-session-publication-view-closed cursor) t
        (che-session-publication-view-ready cursor) nil
        (che-session-publication-view-capture cursor) nil
        (che-session-publication-view-work cursor) nil
        (che-session-publication-view-records cursor) nil
        (che-session-publication-view-tail cursor) nil
        (che-session-publication-view-view cursor) nil
        (che-session-publication-view-environment cursor) nil))

(defun che-session-publication-view--append (cursor record)
  "Append one RECORD in exact wire order to CURSOR."
  (let ((cell (list record)))
    (if (che-session-publication-view-tail cursor)
        (setcdr (che-session-publication-view-tail cursor) cell)
      (setf (che-session-publication-view-records cursor) cell))
    (setf (che-session-publication-view-tail cursor) cell)))

(defun che-session-publication-view--object-bound (object maximum)
  "Check at most MAXIMUM members before any canonical object scan."
  (let ((count 0))
    (while object
      (unless (and (consp object) (consp (car object)) (< count maximum))
        (error "Invalid bounded publication object"))
      (cl-incf count) (setq object (cdr object)))))

(defun che-session-publication-view--part (value)
  "Return private typed VALUE with fixed object shapes checked first."
  (if (che-content-part-p value)
      (copy-che-content-part value)
    (che-session-publication-view--object-bound value 8)
    (let ((data (che-content--validate-object-fields value che-content-part-fields "content part")))
      (che-content-part-create
       :type (alist-get 'type data) :text (alist-get 'text data)
       :attachment-id (alist-get 'attachmentId data) :name (alist-get 'name data)
       :mime-type (alist-get 'mimeType data) :size (alist-get 'size data)
       :sha256 (alist-get 'sha256 data) :metadata (alist-get 'metadata data)))))

(defun che-session-publication-view--part-wire (part)
  "Validate PART's fixed fields; large display strings are checked separately."
  (let ((type (che-content--closed-symbol (che-content-part-type part) che-content-part-types)))
    (unless type (error "Invalid publication part type"))
    (pcase type
      ((or 'text 'reasoning 'tool-result)
       (unless (stringp (che-content-part-text part)) (error "Part requires text")))
      ((or 'image 'file)
       (let ((id (che-content-part-attachment-id part))
             (metadata (che-content-part-metadata part)))
         (unless (and (stringp id) (= (length id) 64)
                      (string-match-p "\\`[0-9a-f]\\{64\\}\\'" id)
                      (equal id (che-content-part-sha256 part))
                      (stringp (che-content-part-name part))
                      (> (length (che-content-part-name part)) 0)
                      (stringp (che-content-part-mime-type part))
                      (> (length (che-content-part-mime-type part)) 0)
                      (or (eq type 'file) (string-prefix-p "image/" (che-content-part-mime-type part)))
                      (integerp (che-content-part-size part)) (>= (che-content-part-size part) 0))
           (error "Invalid publication attachment"))
         (when metadata
           (che-session-publication-view--object-bound metadata 1)
           (let* ((object (che-content--validate-object-fields metadata '(provenance) "attachment metadata"))
                  (provenance (cdar object)))
             (che-session-publication-view--object-bound provenance 4)
             (dolist (entry provenance)
               (unless (or (memq (car entry) '(producer)) (equal (car entry) "producer"))
                 (unless (and (stringp (cdr entry)) (<= (length (cdr entry)) 256))
                   (error "Invalid publication provenance identity")))))
           (setf (che-content-part-metadata part)
                 (che-content--attachment-metadata-normalize metadata))))))
    `((type . ,(symbol-name type)) (text . ,(che-content-part-text part))
      (attachmentId . ,(che-content-part-attachment-id part)) (name . ,(che-content-part-name part))
      (mimeType . ,(che-content-part-mime-type part)) (size . ,(che-content-part-size part))
      (sha256 . ,(che-content-part-sha256 part)) (metadata . ,(che-content-part-metadata part)))))

(defun che-session-publication-view--text (texts)
  "Finalize only TEXTS' explicitly quota-bounded native text atom."
  (when (> (aref texts 3) (* 1024 1024)) (error "Derived text quota"))
  (apply #'concat (aref texts 1)))

(defun che-session-publication-view--advance (cursor)
  "Advance one fixed record, collection member or bounded string fragment."
  (when (> (cl-incf (che-session-publication-view-nodes cursor)) 2000000)
    (error "Publication view work quota"))
  (let* ((frame (pop (che-session-publication-view-work cursor))) (kind (aref frame 0)))
    (pcase kind
      ('root
       (let* ((source (aref frame 1))
              (header (che-session--header-entry source))
              ;; Only tool configuration has a variable conversion in this fixed record.
              (fixed (copy-che-session source)))
         (setf (che-session-tool-config fixed) nil)
         (let ((state (che-session--state-entry fixed)))
           (che-session-publication-view--append cursor header)
           (che-session-publication-view--append cursor state)
           (push (vector 'messages (che-session-messages source) 0)
                 (che-session-publication-view-work cursor))
           (push (vector 'pairs (che-session-tool-config source) (assq 'toolConfig state) nil 'config 0)
                 (che-session-publication-view-work cursor)))))
      ('messages
       (let ((items (aref frame 1)))
         (when items
           (unless (and (consp items) (< (aref frame 2) 100000) (che-message-p (car items)))
             (error "Invalid publication messages"))
           (aset frame 1 (cdr items)) (aset frame 2 (1+ (aref frame 2)))
           (push frame (che-session-publication-view-work cursor))
           (push (vector 'message (car items)) (che-session-publication-view-work cursor)))))
      ('message
       (let* ((message (aref frame 1)) (content (che-message-content message))
              (parts (che-message-content-parts message))
              (record (mapcar (lambda (pair) (cons (car pair) (cdr pair)))
                       `((type . "message") (id . ,(che-message-id message))
                        (role . ,(symbol-name (che-message-role message)))
                        (content . ,(if (stringp content) content "")) (contentParts . nil)
                        (timestamp . ,(format-time-string "%Y-%m-%dT%H:%M:%S" (che-message-timestamp message)))
                        (parentId . ,(che-message-parent-id message)) (branchIds . ,(che-message-branch-ids message))
                        (metadata . nil) (toolCalls . nil)
                        (rawRequest . ,(che-message-raw-request message)) (rawResponse . ,(che-message-raw-response message))))))
         (unless (che-message-timestamp message) (error "Message timestamp missing"))
         (when (and (not parts) (stringp content)) (setq parts (list (che-content-text-part content))))
         (unless (or (listp parts) (vectorp parts)) (setq parts (list parts)))
         (when (and (vectorp parts) (> (length parts) 65536)) (error "Part array quota"))
         (che-session-publication-view--append cursor record)
         (push (vector 'calls (che-message-tool-calls message) (assq 'toolCalls record) nil 0)
               (che-session-publication-view-work cursor))
         (let ((metadata (che-message-metadata message)))
           (if (keywordp (car-safe metadata))
               (push (vector 'pairs metadata (assq 'metadata record) nil 'metadata 0)
                     (che-session-publication-view-work cursor))
             (setcdr (assq 'metadata record) metadata)))
         ;; TEXTS is a head/tail list retained only for nonstring content projection.
         (push (vector 'parts parts 0 (assq 'contentParts record) nil
                       (unless (stringp content) (vector (assq 'content record) nil nil 0)))
               (che-session-publication-view-work cursor))))
      ('parts
       (let* ((items (aref frame 1)) (index (aref frame 2))
              (part (if (vectorp items) (and (< index (length items)) (aref items index))
                      (and (consp items) (car items))))
              (more (if (vectorp items) (< index (length items)) (not (null items)))))
         (if more
             (progn
               (unless (and (< index 65536) (or (vectorp items) (consp items))) (error "Invalid part collection"))
               (aset frame 2 (1+ index))
               (unless (vectorp items) (aset frame 1 (cdr items)))
               (push frame (che-session-publication-view-work cursor))
               (let* ((typed (che-session-publication-view--part part))
                      (wire (che-session-publication-view--part-wire typed))
                      (cell (list wire)) (texts (aref frame 5)))
                 (if (aref frame 4) (setcdr (aref frame 4) cell) (setcdr (aref frame 3) cell))
                 (aset frame 4 cell)
                 (when (and texts (equal (cdar wire) "text"))
                   (let* ((text (che-content-part-text typed)) (entry (list text)))
                     (when (> (aset texts 3 (+ (aref texts 3) (string-bytes text))) (* 1024 1024))
                       (error "Derived text quota"))
                     (if (aref texts 2) (setcdr (aref texts 2) entry) (aset texts 1 entry))
                     (aset texts 2 entry)))
                 (when (member (cdar wire) '("image" "file"))
                   (push (vector 'display (che-content-part-name typed) 0) (che-session-publication-view-work cursor))
                   (push (vector 'display (che-content-part-mime-type typed) 0) (che-session-publication-view-work cursor)))))
           (when (aref frame 5)
             ;; Native concat finalizes only the explicitly quota-bounded text atom.
             (setcdr (aref (aref frame 5) 0) (che-session-publication-view--text (aref frame 5)))))))
      ('display
       (let* ((text (aref frame 1)) (start (aref frame 2)) (end (min (length text) (+ start 1024))))
         (unless (che-content--safe-display-string-p (substring text start end)) (error "Invalid display string"))
         (when (< end (length text)) (aset frame 2 end) (push frame (che-session-publication-view-work cursor)))))
      ('pairs
       (let ((items (aref frame 1)) (mode (aref frame 4)))
         (when items
           (unless (and (consp items) (symbolp (car items)) (< (aref frame 5) 65536)) (error "Invalid publication pairs"))
           (when (eq mode 'config)
             (unless (and (consp (cdr items)) (< (aref frame 5) 7)
                          (or (eq (car items) :advertised-tools)
                              (memq (car items) (mapcar #'cdr che-session--tool-config-key-map))))
               (error "Invalid publication config")))
           (aset frame 1 (cddr items)) (aset frame 5 (1+ (aref frame 5)))
           (push frame (che-session-publication-view-work cursor))
           (unless (and (eq mode 'config) (eq (car items) :advertised-tools))
             (let* ((key (car items)) (value (cadr items))
                    (entry (cons (if (or (eq mode 'metadata) (keywordp key))
                                      (substring (symbol-name key) 1) (symbol-name key))
                                 (if (eq mode 'metadata) (che-session--message-metadata-value-to-json value) value)))
                    (cell (list entry)))
               (if (aref frame 3) (setcdr (aref frame 3) cell) (setcdr (aref frame 2) cell))
               (aset frame 3 cell)
               (when (eq mode 'config)
                 (cond ((null value) (setcdr entry :json-false))
                       ((listp value)
                        (push (vector 'symbols value entry nil nil 0 t)
                              (che-session-publication-view-work cursor))))))))))
      ('symbols
       (let ((items (aref frame 1)))
         (if items
             (progn
               (unless (and (consp items) (< (aref frame 5) 65536)) (error "Config list quota"))
               (aset frame 5 (1+ (aref frame 5)))
               (unless (symbolp (car items)) (aset frame 6 nil))
               (let ((cell (list (and (symbolp (car items)) (symbol-name (car items))))))
                 (if (aref frame 4) (setcdr (aref frame 4) cell) (aset frame 3 cell)) (aset frame 4 cell))
               (aset frame 1 (cdr items)) (push frame (che-session-publication-view-work cursor)))
           (when (aref frame 6)
             (let ((array (make-vector (aref frame 5) nil)))
               (push (vector 'array (aref frame 3) array 0 (aref frame 2))
                     (che-session-publication-view-work cursor)))))))
      ('array
       (if (aref frame 1)
           (progn (aset (aref frame 2) (aref frame 3) (car (aref frame 1)))
                  (aset frame 1 (cdr (aref frame 1))) (aset frame 3 (1+ (aref frame 3)))
                  (push frame (che-session-publication-view-work cursor)))
         (setcdr (aref frame 4) (aref frame 2))))
      ('calls
       (let ((items (aref frame 1)))
         (when items
           (unless (and (consp items) (< (aref frame 4) 65536)) (error "Invalid call collection"))
           (aset frame 1 (cdr items)) (aset frame 4 (1+ (aref frame 4)))
           (push frame (che-session-publication-view-work cursor))
           (push (vector 'call (car items) (list :id nil :name nil :arguments nil) frame 0 nil)
                 (che-session-publication-view-work cursor)))))
      ('call
       (let ((items (aref frame 1)))
         (if items
             (progn
               (unless (and (consp items) (consp (cdr items)) (< (aref frame 4) 65536)) (error "Invalid call pairs"))
               ;; plist-get uses the first occurrence of a key.
               (when (memq (car items) '(:id :name :arguments))
                 (unless (memq (car items) (aref frame 5))
                   (setf (plist-get (aref frame 2) (car items)) (cadr items))
                   (aset frame 5 (cons (car items) (aref frame 5)))))
               (aset frame 1 (cddr items)) (aset frame 4 (1+ (aref frame 4)))
               (push frame (che-session-publication-view-work cursor)))
           (let* ((wire (che-session--serialize-tool-call (aref frame 2))) (cell (list wire)) (parent (aref frame 3)))
             (if (aref parent 3) (setcdr (aref parent 3) cell) (setcdr (aref parent 2) cell))
             (aset parent 3 cell)))))
      (_ (error "Invalid publication view opcode")))))

(defun che-session-publication-view-step (cursor &optional nodes seconds)
  "Advance NODES/default64 under soft SECONDS/default2ms; output stays private."
  (condition-case nil
      (let ((limit (or nodes 64)) (budget (or seconds 0.002)) (start (float-time)) (count 0)
            (capture (che-session-publication-view-capture cursor)))
        (unless (and (not (che-session-publication-view-closed cursor))
                     (not (che-session-publication-view-taken cursor))
                     (che-session-publication-capture-ready capture)
                     (not (che-session-publication-capture-closed capture))
                     (equal (che-session-publication-view-environment cursor)
                            (che-session-publication-view--environment))
                     (integerp limit) (<= 1 limit 64) (numberp budget) (> budget 0))
          (error "Invalid publication view state"))
        (while (and (che-session-publication-view-work cursor) (< count limit)
                    (< (- (float-time) start) budget))
          (che-session-publication-view--advance cursor) (cl-incf count))
        (when (not (che-session-publication-view-work cursor))
          (let ((records (che-session-publication-view-records cursor)))
            (setf (che-session-publication-view-ready cursor) t
                  (che-session-publication-view-view cursor)
                  (list :header (car records) :state (cadr records) :messages (cddr records)))))
        (che-session-publication-view-ready cursor))
    (error (che-session-publication-view-close cursor) (error "Publication view refused"))))

(defun che-session-publication-view-take (cursor)
  "Take CURSOR's private record view once; this never publishes or admits it."
  (condition-case nil
      (progn
        (unless (and (che-session-publication-view-ready cursor)
                     (not (che-session-publication-view-taken cursor))
                     (not (che-session-publication-capture-closed (che-session-publication-view-capture cursor)))
                     (equal (che-session-publication-view-environment cursor) (che-session-publication-view--environment)))
          (error "Private publication view unavailable"))
        (let ((view (che-session-publication-view-view cursor)))
          (che-session-publication-view-close cursor)
          (setf (che-session-publication-view-taken cursor) t)
          view))
    (error (che-session-publication-view-close cursor) (error "Private publication view unavailable"))))

(provide 'che-session-publication-view)
;;; che-session-publication-view.el ends here
