;;; che-edit.el --- Edit operations for code capability -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Author: che contributors
;; Keywords: chat, code, edit

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This module provides the edit operations code capability adds.
;; Implements atomic, reversible code edits with backup support.

;;; Code:

(require 'cl-lib)
(require 'che-files)

;; ------------------------------------------------------------------
;; Customization
;; ------------------------------------------------------------------

(defgroup che-edit nil
  "Edit operations a code-capable session offers."
  :group 'che-code
  :prefix "che-edit-")

(defcustom che-edit-backup-directory
  (expand-file-name "~/.che/backups/")
  "Directory for edit backups."
  :type 'directory
  :group 'che-edit)

(defcustom che-edit-keep-backups 7
  "Number of days to keep backups."
  :type 'integer
  :group 'che-edit)

;; ------------------------------------------------------------------
;; Data Structures
;; ------------------------------------------------------------------

(cl-defstruct che-edit
  "A code edit operation."
  id                    ; Unique identifier
  type                  ; Type: generate, patch, rewrite, insert, delete
  file                  ; Target file path
  description           ; Human-readable description
  original-content      ; Original content for undo
  new-content           ; New content
  range                 ; (start . end) line range, or nil for whole file
  timestamp             ; Creation time
  applied-p             ; Whether edit has been applied
  backup-file           ; Path to backup file
  preview-shown-p)      ; Whether preview was shown

;; ------------------------------------------------------------------
;; Edit Creation
;; ------------------------------------------------------------------

(defun che-edit-create (type file description original new &optional range)
  "Create a new edit.

TYPE is one of: generate, patch, rewrite, insert, delete
FILE is the target file path
DESCRIPTION describes the change
ORIGINAL is the original content
NEW is the new content
Optional RANGE is (start . end) line range."
  (make-che-edit
   :id (format "edit-%s-%s"
               (format-time-string "%Y%m%d%H%M%S")
               (random 10000))
   :type type
   :file file
   :description description
   :original-content original
   :new-content new
   :range range
   :timestamp (current-time)
   :applied-p nil
   :backup-file nil
   :preview-shown-p nil))

(defun che-edit-create-generate (file content description)
  "Create a 'generate edit for creating new FILE with CONTENT."
  (che-edit-create 'generate file description "" content nil))

(defun che-edit-create-patch (file original new range description)
  "Create a 'patch edit for partial modification.
RANGE is (start-line . end-line)."
  (che-edit-create 'patch file description original new range))

(defun che-edit-create-rewrite (file original new description)
  "Create a 'rewrite edit for replacing entire file."
  (che-edit-create 'rewrite file description original new nil))

(defun che-edit-create-insert (file original new position description)
  "Create an 'insert edit for inserting at POSITION.
POSITION is a line number."
  (che-edit-create 'insert file description original new (cons position position)))

(defun che-edit-create-delete (file original range description)
  "Create a 'delete edit for deleting RANGE.
RANGE is (start-line . end-line)."
  (che-edit-create 'delete file description original "" range))

;; ------------------------------------------------------------------
;; Edit Application
;; ------------------------------------------------------------------

(defun che-edit-apply (edit)
  "Apply EDIT to the file system.
Returns t on success, nil on failure."
  (when (che-edit-applied-p edit)
    (error "Edit already applied: %s" (che-edit-id edit)))
  
  (condition-case err
      (progn
        (che-files--refresh-clean-visiting-buffer
         (che-files--safe-path-p (che-edit-file edit)))
        ;; Create backup
        (che-edit--create-backup edit)
        ;; Apply the edit
        (che-edit--write-content edit)
        ;; Mark as applied
        (setf (che-edit-applied-p edit) t)
        ;; Update file buffer if open
        (che-edit--refresh-file-buffer (che-edit-file edit))
        t)
    (error
     (message "Failed to apply edit: %s" (error-message-string err))
     nil)))

(defun che-edit-undo (edit)
  "Undo EDIT by restoring from backup.
Returns t on success, nil on failure."
  (unless (che-edit-applied-p edit)
    (error "Edit not yet applied: %s" (che-edit-id edit)))
  
  (let ((backup-file (che-edit-backup-file edit)))
    (unless (and backup-file (file-exists-p backup-file))
      (error "Backup file not found for edit: %s" (che-edit-id edit)))
    
    (condition-case err
        (progn
          (che-files--refresh-clean-visiting-buffer
           (che-files--safe-path-p (che-edit-file edit)))
          ;; Restore from backup
          (copy-file backup-file (che-edit-file edit) t)
          ;; Mark as not applied
          (setf (che-edit-applied-p edit) nil)
          ;; Update file buffer
          (che-edit--refresh-file-buffer (che-edit-file edit))
          t)
      (error
       (message "Failed to undo edit: %s" (error-message-string err))
       nil))))

(defun che-edit--write-content (edit)
  "Write edit content to file.
The target path goes through the same validation as the file tools,
so inline edits cannot escape the allowed directories."
  (let* ((file (che-files--safe-path-p (che-edit-file edit)))
         (new-content (che-edit-new-content edit))
         (range (che-edit-range edit))
         (type (che-edit-type edit)))
    (che-files--refresh-clean-visiting-buffer file)
    (pcase type
      ;; Generate: create new file
      ('generate
       (che-edit--ensure-directory (file-name-directory file))
       (with-temp-file file
         (insert new-content)))
      
      ;; Rewrite: replace entire file
      ('rewrite
       (with-temp-file file
         (insert new-content)))
      
      ;; Patch: modify specific range
      ('patch
       (let* ((original-content (che-edit--read-file file))
              (lines (split-string original-content "\n"))
              (start (car range))
              (end (cdr range)))
         ;; Replace lines start to end with new content
         (let ((new-lines (append
                           (cl-subseq lines 0 (1- start))
                           (split-string new-content "\n")
                           (cl-subseq lines end))))
           (with-temp-file file
             (insert (mapconcat #'identity new-lines "\n"))
             (unless (string-suffix-p "\n" new-content)
               (insert "\n"))))))
      
      ;; Insert: insert at position
      ('insert
       (let* ((original-content (che-edit--read-file file))
              (lines (split-string original-content "\n"))
              (pos (car range)))
         (let ((new-lines (append
                           (cl-subseq lines 0 pos)
                           (split-string new-content "\n")
                           (cl-subseq lines pos))))
           (with-temp-file file
             (insert (mapconcat #'identity new-lines "\n"))
             (unless (string-suffix-p "\n" new-content)
               (insert "\n"))))))
      
      ;; Delete: delete range
      ('delete
       (let* ((original-content (che-edit--read-file file))
              (lines (split-string original-content "\n"))
              (start (car range))
              (end (cdr range)))
         (let ((new-lines (append
                           (cl-subseq lines 0 (1- start))
                           (cl-subseq lines end))))
           (with-temp-file file
             (insert (mapconcat #'identity new-lines "\n"))))))
      
      (_ (error "Unknown edit type: %s" type)))
    (che-files--refresh-clean-visiting-buffer file)))

(defun che-edit--read-file (file)
  "Read content of FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun che-edit--ensure-directory (dir)
  "Ensure DIR exists."
  (unless (file-directory-p dir)
    (make-directory dir t)))

;; ------------------------------------------------------------------
;; Backup Management
;; ------------------------------------------------------------------

(defun che-edit--create-backup (edit)
  "Create backup for EDIT."
  (che-edit--ensure-directory che-edit-backup-directory)
  (let* ((file (che-edit-file edit))
         (backup-file (expand-file-name
                       (format "%s.%s.bak"
                               (file-name-nondirectory file)
                               (che-edit-id edit))
                       che-edit-backup-directory)))
    ;; Copy original file to backup
    (when (file-exists-p file)
      (copy-file file backup-file t))
    (setf (che-edit-backup-file edit) backup-file)
    ;; Clean old backups
    (che-edit--cleanup-backups)))

(defun che-edit--cleanup-backups ()
  "Remove backups older than che-edit-keep-backups days."
  (when (file-directory-p che-edit-backup-directory)
    (let ((cutoff-time (time-subtract (current-time)
                                      (days-to-time che-edit-keep-backups))))
      (dolist (file (directory-files che-edit-backup-directory t "\\.bak$"))
        (when (time-less-p (nth 5 (file-attributes file)) cutoff-time)
          (delete-file file))))))

(defun che-edit--refresh-file-buffer (file)
  "Refresh any buffer visiting FILE.
Buffers with unsaved modifications are rejected so user edits are never
discarded or silently shadowed by a disk write."
  (che-files--refresh-clean-visiting-buffer
   (che-files--safe-path-p file)))

;; ------------------------------------------------------------------
;; Validation
;; ------------------------------------------------------------------

(defun che-edit-validate (edit)
  "Validate EDIT before applying.
Returns list of errors, or nil if valid."
  (let (errors)
    ;; Check file path
    (let ((file (che-edit-file edit)))
      (unless (and file (stringp file) (> (length file) 0))
        (push "Invalid file path" errors))
      ;; For non-generate edits, file should exist
      (unless (eq (che-edit-type edit) 'generate)
        (unless (file-exists-p file)
          (push (format "File does not exist: %s" file) errors))))
    
    ;; Check content
    (unless (stringp (che-edit-new-content edit))
      (push "New content is not a string" errors))
    
    ;; Check range for patch/insert/delete
    (when (memq (che-edit-type edit) '(patch insert delete))
      (let ((range (che-edit-range edit)))
        (unless (and range (consp range)
                     (integerp (car range)) (integerp (cdr range))
                     (> (car range) 0) (>= (cdr range) (car range)))
          (push "Invalid range" errors))))
    
    (nreverse errors)))

;; ------------------------------------------------------------------
;; User Commands
;; ------------------------------------------------------------------

(defvar che-edit--history nil
  "History of edits in current session.")

;;;###autoload
(defun che-edit-list-history ()
  "List edit history."
  (interactive)
  (with-current-buffer (get-buffer-create "*che-edit-history*")
    (erase-buffer)
    (insert "Edit History\n")
    (insert "============\n\n")
    (if che-edit--history
        (dolist (edit (reverse che-edit--history))
          (insert (format "[%s] %s: %s (%s) %s\n"
                         (if (che-edit-applied-p edit) "✓" " ")
                         (che-edit-id edit)
                         (che-edit-file edit)
                         (che-edit-type edit)
                         (or (che-edit-description edit) ""))))
      (insert "No edits in history.\n"))
    (pop-to-buffer (current-buffer))))

;;;###autoload
(defun che-edit-undo-last ()
  "Undo the most recent applied edit."
  (interactive)
  (let ((last-edit (cl-find-if #'che-edit-applied-p
                               che-edit--history)))
    (if last-edit
        (progn
          (message "Undoing edit: %s" (che-edit-description last-edit))
          (che-edit-undo last-edit))
      (message "No applied edit to undo"))))

;; ------------------------------------------------------------------
;; Utility Functions
;; ------------------------------------------------------------------

(defun che-edit-add-to-history (edit)
  "Add EDIT to history."
  (push edit che-edit--history))

(defun che-edit-get-last ()
  "Get the most recent edit."
  (car che-edit--history))

(defun che-edit-format-for-display (edit)
  "Format EDIT for display."
  (format "%s %s: %s (%d lines changed)"
          (upcase (symbol-name (che-edit-type edit)))
          (file-name-nondirectory (che-edit-file edit))
          (or (che-edit-description edit) "No description")
          (let ((orig-lines (length (split-string
                                     (che-edit-original-content edit) "\n")))
                (new-lines (length (split-string
                                    (che-edit-new-content edit) "\n"))))
            (abs (- new-lines orig-lines)))))

;; ------------------------------------------------------------------
;; Quick Edit Commands
;; ------------------------------------------------------------------

;;;###autoload
(defun che-edit-apply-patch (file search replace)
  "Apply a simple patch to FILE, replacing SEARCH with REPLACE."
  (interactive
   (list (read-file-name "File: ")
         (read-string "Search: ")
         (read-string "Replace: ")))
  (let* ((content (che-edit--read-file file))
         (new-content (replace-regexp-in-string
                       (regexp-quote search) replace content t t)))
    (if (string= content new-content)
        (message "No changes made")
      (let ((edit (che-edit-create-patch
                   file content new-content
                   (cons 1 (length (split-string content "\n")))
                   (format "Replace '%s' with '%s'" search replace))))
        (che-edit-add-to-history edit)
        (che-edit-apply edit)
        (message "Patch applied")))))

;; ------------------------------------------------------------------
;; Provide
;; ------------------------------------------------------------------

(provide 'che-edit)
;;; che-edit.el ends here
