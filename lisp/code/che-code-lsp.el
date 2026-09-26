;;; che-code-lsp.el --- Public Emacs semantic adapter -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; This adapter deliberately talks only to public Emacs APIs.  An already
;; active semantic service can surface through xref, imenu and flymake, but
;; this module never starts a service and never inspects client internals.

;;; Code:

(require 'cl-lib)
(require 'imenu)
(require 'xref)
(require 'flymake)
(require 'subr-x)
(require 'che-code-intelligence)

(declare-function treesit-node-at "treesit" (position &optional parser-or-lang named))
(declare-function treesit-node-type "treesit" (node))
(declare-function treesit-node-start "treesit" (node))
(declare-function treesit-node-end "treesit" (node))
(declare-function treesit-parser-list "treesit" (&optional buffer))

(defun che-code-lsp--request-buffer (request)
  "Return an existing semantic buffer for REQUEST."
  (let ((buffer (plist-get request :buffer))
        (path (plist-get request :path)))
    (cond
     ((buffer-live-p buffer) buffer)
     ((and path (find-buffer-visiting path)))
     (t nil))))

(defun che-code-lsp--xref-backend (buffer)
  "Return the public xref backend active in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (ignore-errors (xref-find-backend)))))

(defun che-code-lsp--imenu-available-p (buffer)
  "Return non-nil when BUFFER can produce an imenu index."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (or imenu-create-index-function
             (derived-mode-p 'prog-mode)))))

(defun che-code-lsp-available-p (&optional buffer)
  "Return non-nil when BUFFER has public semantic information.

BUFFER defaults to the current buffer."
  (let ((buffer (or buffer (current-buffer))))
    (and (buffer-live-p buffer)
         (or (che-code-lsp--xref-backend buffer)
             (che-code-lsp--imenu-available-p buffer)
             (with-current-buffer buffer
               (and (bound-and-true-p flymake-mode)
                    (fboundp 'flymake-diagnostics)))
             (and (fboundp 'treesit-parser-list)
                  (treesit-parser-list buffer))))))

(defun che-code-lsp--available-p (request operation)
  "Return non-nil when public APIs can answer OPERATION for REQUEST."
  (let ((buffer (che-code-lsp--request-buffer request)))
    (pcase operation
      ((or 'definition 'references)
       (che-code-lsp--xref-backend buffer))
      ('symbols (che-code-lsp--imenu-available-p buffer))
      ('diagnostics
       (and (buffer-live-p buffer)
            (with-current-buffer buffer (bound-and-true-p flymake-mode))))
      (_ nil))))

(defun che-code-lsp--position (request buffer)
  "Return REQUEST position constrained to BUFFER."
  (with-current-buffer buffer
    (max (point-min) (min (point-max) (or (plist-get request :position) (point))))))

(defun che-code-lsp--identifier (request buffer)
  "Return the identifier requested by REQUEST in BUFFER."
  (or (plist-get request :symbol)
      (with-current-buffer buffer
        (save-excursion
          (goto-char (che-code-lsp--position request buffer))
          (thing-at-point 'symbol t)))))

(defun che-code-lsp--xref-item (item name kind)
  "Convert xref ITEM for NAME and KIND to a facade item."
  (condition-case nil
      (let* ((location (xref-item-location item))
             (marker (xref-location-marker location))
             (buffer (and (markerp marker) (marker-buffer marker)))
             (path (or (and buffer (buffer-file-name buffer))
                       (xref-location-group location))))
        (when (and path marker buffer)
          (with-current-buffer buffer
            (save-excursion
              (goto-char marker)
              (list :path path
                    :line (line-number-at-pos)
                    :column (current-column)
                    :name name
                    :kind kind
                    :confidence 0.96
                    :source 'xref
                    :detail (xref-item-summary item))))))
    (error nil)))

(defun che-code-lsp--query-xref (request operation buffer)
  "Query public xref for REQUEST OPERATION in BUFFER."
  (let* ((backend (che-code-lsp--xref-backend buffer))
         (identifier (che-code-lsp--identifier request buffer)))
    (if (or (null backend) (string-empty-p (or identifier "")))
        (list :status 'unavailable :reason "No active xref backend or identifier")
      (condition-case err
          (let* ((raw (pcase operation
                        ('definition (xref-backend-definitions backend identifier))
                        ('references (xref-backend-references backend identifier))))
                 (items (delq nil
                              (mapcar
                               (lambda (item)
                                 (che-code-lsp--xref-item item identifier operation))
                               raw))))
            (list :status (if items 'ok 'empty)
                  :revision (format "buffer-%d" (buffer-chars-modified-tick buffer))
                  :items items))
        (error (list :status 'error :reason (error-message-string err)))))))

(defun che-code-lsp--flatten-imenu (index path &optional prefix)
  "Flatten imenu INDEX from PATH, adding optional PREFIX."
  (let (items)
    (dolist (entry index)
      (when (and (consp entry) (stringp (car entry)))
        (let ((name (if prefix (concat prefix "." (car entry)) (car entry)))
              (location (cdr entry)))
          (cond
           ((and (listp location) (not (markerp location)))
            (setq items
                  (nconc items (che-code-lsp--flatten-imenu location path name))))
           ((or (markerp location) (integer-or-marker-p location))
            (let ((position (if (markerp location) (marker-position location) location)))
              (save-excursion
                (goto-char position)
                (push (list :path path
                            :line (line-number-at-pos)
                            :column (current-column)
                            :name name
                            :kind 'symbol
                            :confidence 0.88
                            :source 'imenu)
                      items))))))))
    items))

(defun che-code-lsp--query-symbols (buffer)
  "Return public imenu symbols from BUFFER."
  (with-current-buffer buffer
    (condition-case err
        (let* ((creator (or imenu-create-index-function
                            #'imenu-default-create-index-function))
               (index (funcall creator))
               (items (che-code-lsp--flatten-imenu index (buffer-file-name buffer))))
          (list :status (if items 'ok 'empty)
                :revision (format "buffer-%d" (buffer-chars-modified-tick))
                :items items))
      (error (list :status 'error :reason (error-message-string err))))))

(defun che-code-lsp--diagnostic-item (diagnostic buffer)
  "Convert Flymake DIAGNOSTIC in BUFFER to a facade item."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (flymake-diagnostic-beg diagnostic))
      (list :path (buffer-file-name buffer)
            :line (line-number-at-pos)
            :column (current-column)
            :name (flymake-diagnostic-text diagnostic)
            :kind (flymake-diagnostic-type diagnostic)
            :confidence 1.0
            :source 'flymake
            :detail (flymake-diagnostic-text diagnostic)))))

(defun che-code-lsp--query-diagnostics (buffer)
  "Return public Flymake diagnostics for BUFFER."
  (with-current-buffer buffer
    (condition-case err
        (let ((items (mapcar
                      (lambda (diagnostic)
                        (che-code-lsp--diagnostic-item diagnostic buffer))
                      (flymake-diagnostics))))
          (list :status (if items 'ok 'empty)
                :revision (format "buffer-%d" (buffer-chars-modified-tick))
                :items items))
      (error (list :status 'error :reason (error-message-string err))))))

(defun che-code-lsp--query (request operation callback)
  "Answer REQUEST OPERATION asynchronously through public Emacs APIs."
  (let ((buffer (che-code-lsp--request-buffer request)))
    (run-at-time
     0 nil
     (lambda ()
       (funcall
        callback
        (if (not (buffer-live-p buffer))
            (list :status 'unavailable :reason "No existing file buffer")
          (pcase operation
            ((or 'definition 'references)
             (che-code-lsp--query-xref request operation buffer))
            ('symbols (che-code-lsp--query-symbols buffer))
            ('diagnostics (che-code-lsp--query-diagnostics buffer))
            (_ (list :status 'unavailable
                     :reason "Operation is not exposed by public Emacs APIs")))))))))

(defun che-code-lsp-backend ()
  "Return the public Emacs semantic backend descriptor."
  (make-che-code-intelligence-backend
   :name 'xref
   :priority 10
   :operations '(definition references symbols diagnostics)
   :available #'che-code-lsp--available-p
   :query #'che-code-lsp--query))

(provide 'che-code-lsp)
;;; che-code-lsp.el ends here
