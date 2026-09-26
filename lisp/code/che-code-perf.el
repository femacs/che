;;; che-code-perf.el --- Performance optimization for che -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Incremental indexing, bounded background work, cache cleanup and file
;; watchers for the semantic code-intelligence facade.

;;; Code:

(require 'cl-lib)
(require 'che-code-intel)

;; ------------------------------------------------------------------
;; Incremental Indexing
;; ------------------------------------------------------------------

(defvar che-code-perf--file-modtimes (make-hash-table :test 'equal)
  "Hash table of file path -> last modified time.")

(defun che-code-perf-get-changed-files (project-root)
  "Get list of changed files in PROJECT-ROOT since last index."
  (let ((files (che-code-intel--find-source-files project-root))
        (changed nil))
    (dolist (file files)
      (let ((current-mtime (file-attribute-modification-time
                           (file-attributes file)))
            (last-mtime (gethash file che-code-perf--file-modtimes)))
        (when (or (null last-mtime)
                  (time-less-p last-mtime current-mtime))
          (push file changed))))
    changed))

(defun che-code-perf-update-modtimes (files)
  "Update modification times for FILES."
  (dolist (file files)
    (when (file-exists-p file)
      (puthash file
              (file-attribute-modification-time (file-attributes file))
              che-code-perf--file-modtimes))))

;;;###autoload
(defun che-code-intel-incremental-update (project-root)
  "Incrementally update index for PROJECT-ROOT.
Only re-indexes changed files."
  (interactive (list (che-code--detect-project-root)))
  (let ((index (che-code-intel-get-index project-root)))
    (if (null index)
        (progn
          (setq index (che-code-intel-index-project project-root))
          (che-code-perf-update-modtimes (che-code-index-files index))
          index)
      (let ((changed-files (che-code-perf-get-changed-files project-root)))
        (if (null changed-files)
            (progn
              (message "No files changed since last index")
              index)
          (message "Incrementally updating %d changed files..."
                   (length changed-files))
          (dolist (file changed-files)
            (che-code-perf--remove-file-from-index index file))
          (dolist (file changed-files)
            (che-code-intel--index-file-symbols index file))
          (dolist (file changed-files)
            (che-code-intel--index-file-references index file))
          (che-code-intel--build-call-graph index)
          (che-code-perf-update-modtimes changed-files)
          (che-code-intel-save-index index)
          (message "Incremental update complete")
          index)))))

(defun che-code-perf--remove-file-from-index (index file)
  "Remove all entries for FILE from INDEX."
  ;; Remove from files list
  (setf (che-code-index-files index)
        (delete file (che-code-index-files index)))
  ;; Remove symbols from this file
  (let ((new-symbols (make-hash-table :test 'equal)))
    (maphash (lambda (name syms)
              (let ((filtered (cl-remove-if
                              (lambda (s)
                                (string= (che-code-symbol-file s) file))
                              syms)))
                (when filtered
                  (puthash name filtered new-symbols))))
            (che-code-index-symbols index))
    (setf (che-code-index-symbols index) new-symbols))
  ;; Remove references from this file
  (let ((new-refs (make-hash-table :test 'equal)))
    (maphash (lambda (name refs)
              (let ((filtered (cl-remove-if
                              (lambda (r)
                                (string= (che-code-reference-file r) file))
                              refs)))
                (when filtered
                  (puthash name filtered new-refs))))
            (che-code-index-references index))
    (setf (che-code-index-references index) new-refs)))

;; ------------------------------------------------------------------
;; Background Indexing
;; ------------------------------------------------------------------

(defvar che-code-perf--background-process nil
  "Background indexing process.")

(defvar che-code-perf--background-queue nil
  "Queue of files to index in background.")

(defvar che-code-perf--background-timer nil
  "Idle timer for background indexing.")

;;;###autoload
(defun che-code-intel-start-background-index (project-root)
  "Start background indexing for PROJECT-ROOT."
  (interactive (list (che-code--detect-project-root)))
  ;; Stop existing process
  (che-code-intel-stop-background-index)
  ;; Initialize queue
  (setq che-code-perf--background-queue
       (che-code-intel--find-source-files project-root))
  ;; Use an idle timer instead of a dummy subprocess.
  (setq che-code-perf--background-process t)
  ;; Process files one by one
  (che-code-perf--process-next-background-file project-root)
  (message "Background indexing started"))

(defun che-code-perf--process-next-background-file (project-root)
  "Process next file in background queue."
  (when (and che-code-perf--background-process
            che-code-perf--background-queue)
    (let ((file (pop che-code-perf--background-queue))
          (index (or (che-code-intel-get-index project-root)
                     (che-code-intel-index-project project-root))))
      (when (and file index)
        ;; Index file
        (che-code-intel--index-file-symbols index file)
        ;; Schedule next
        (setq che-code-perf--background-timer
              (run-with-idle-timer 0.1 nil
                                   #'che-code-perf--process-next-background-file
                                   project-root)))
      (when (and (null che-code-perf--background-queue) index)
        (che-code-intel-save-index index)
        (setq che-code-perf--background-process nil)
        (setq che-code-perf--background-timer nil)
        (message "Background indexing complete")))))

;;;###autoload
(defun che-code-intel-stop-background-index ()
  "Stop background indexing."
  (interactive)
  (when (timerp che-code-perf--background-timer)
    (cancel-timer che-code-perf--background-timer)
    (setq che-code-perf--background-timer nil))
  (when (processp che-code-perf--background-process)
    (delete-process che-code-perf--background-process)
    (setq che-code-perf--background-process nil))
  (setq che-code-perf--background-process nil)
  (setq che-code-perf--background-queue nil)
  (message "Background indexing stopped"))

;; ------------------------------------------------------------------
;; Cache Management
;; ------------------------------------------------------------------

(defcustom che-code-perf-cache-max-size (* 100 1024 1024)
  "Maximum cache size in bytes (default 100MB)."
  :type 'integer)

(defcustom che-code-perf-cache-max-age (* 7 24 60 60)
  "Maximum cache age in seconds (default 7 days)."
  :type 'integer)

(defun che-code-perf-cleanup-cache ()
  "Clean up old and large cache files."
  (interactive)
  (let ((cache-dir che-code-intel-index-directory)
       (total-size 0)
       (cutoff-time (time-subtract (current-time)
                                   (seconds-to-time che-code-perf-cache-max-age)))
       (files nil))
    ;; Collect all cache files
    (when (file-directory-p cache-dir)
      (dolist (file (directory-files cache-dir t "\\.json$"))
        (let ((attrs (file-attributes file)))
          (push (list :path file
                     :size (file-attribute-size attrs)
                     :mtime (file-attribute-modification-time attrs))
               files))))
    ;; Remove old files
    (dolist (file-info files)
      (when (time-less-p (plist-get file-info :mtime) cutoff-time)
        (delete-file (plist-get file-info :path))
        (message "Removed old cache: %s" (plist-get file-info :path))))
    ;; Check total size
    (setq files (cl-remove-if-not (lambda (f) (file-exists-p (plist-get f :path))) files))
    (setq total-size (cl-reduce #'+ files :key (lambda (f) (plist-get f :size))))
    ;; Remove oldest files if over size limit
    (when (> total-size che-code-perf-cache-max-size)
      (setq files (sort files (lambda (a b)
                               (time-less-p (plist-get a :mtime)
                                           (plist-get b :mtime)))))
      (while (and files (> total-size che-code-perf-cache-max-size))
        (let ((file (pop files)))
          (setq total-size (- total-size (plist-get file :size)))
          (delete-file (plist-get file :path))
          (message "Removed cache to free space: %s" (plist-get file :path)))))
    (message "Cache cleanup complete")))

;; ------------------------------------------------------------------
;; File Watchers
;; ------------------------------------------------------------------

(defvar che-code-perf--file-watchers nil
  "List of active file watchers.")

(defun che-code-perf-setup-watchers (project-root)
  "Set up file watchers for PROJECT-ROOT."
  (interactive (list (che-code--detect-project-root)))
  ;; Clean up existing watchers
  (che-code-perf-cleanup-watchers)
  ;; Set up new watcher if file-notify is available
  (when (fboundp 'file-notify-add-watch)
    (let ((watch (file-notify-add-watch
                 project-root
                 '(change attribute)
                 #'che-code-perf--file-change-callback)))
      (push watch che-code-perf--file-watchers)
      (message "File watchers set up for %s" project-root))))

(defun che-code-perf--file-change-callback (event)
  "Handle file change EVENT."
  (let* ((desc (cadr event))
        (action (caddr event))
        (file (cadddr event)))
    (when (and file (member action '(changed created)))
      ;; Schedule incremental update
      (run-with-idle-timer 2 nil #'che-code-perf--schedule-update file))))

(defvar che-code-perf--pending-updates nil
  "Set of files pending update.")

(defun che-code-perf--schedule-update (file)
  "Schedule update for FILE."
  (add-to-list 'che-code-perf--pending-updates file)
  (run-with-idle-timer 5 nil #'che-code-perf--process-pending-updates))

(defun che-code-perf--process-pending-updates ()
  "Process all pending file updates."
  (when che-code-perf--pending-updates
    (let ((files che-code-perf--pending-updates))
      (setq che-code-perf--pending-updates nil)
      ;; Update index for these files
      (dolist (file files)
        (message "Updating index for %s" file))
      ;; Trigger incremental update
      (che-code-intel-incremental-update (che-code--detect-project-root)))))

(defun che-code-perf-cleanup-watchers ()
  "Clean up file watchers."
  (dolist (watch che-code-perf--file-watchers)
    (when (fboundp 'file-notify-rm-watch)
      (ignore-errors (file-notify-rm-watch watch))))
  (setq che-code-perf--file-watchers nil))

;; ------------------------------------------------------------------
;; Context Optimization
;; ------------------------------------------------------------------

(defun che-code-perf-optimize-context-size (context target-tokens)
  "Optimize CONTEXT to fit within TARGET-TOKENS.
Removes low-priority content if needed."
  (let ((current (che-context-code-total-tokens context)))
    (while (> current target-tokens)
      ;; Try to truncate a file first
      (let ((largest (che-code-perf--find-largest-truncatable context)))
        (if largest
            (progn
              (che-context-code--truncate-file-context largest)
              (setq current (che-context-code--recalculate-tokens context)))
          ;; Remove lowest priority source
          (che-context-code--remove-lowest-priority context)
          (setq current (che-context-code--recalculate-tokens context)))))
    context))

(defun che-code-perf--find-largest-truncatable (context)
  "Find the largest file in CONTEXT that can be truncated."
  (cl-find-if (lambda (fc)
               (and (> (che-code-file-context-tokens fc) 100)
                    (null (che-code-file-context-line-range fc))))
             (che-code-context-files context)))

;; ------------------------------------------------------------------
;; Commands
;; ------------------------------------------------------------------

;;;###autoload
(defun che-code-incremental-index ()
  "Incrementally update index for current project."
  (interactive)
  (che-code-intel-incremental-update (che-code--detect-project-root)))

;;;###autoload
(defun che-code-start-background-index ()
  "Start background indexing."
  (interactive)
  (che-code-intel-start-background-index (che-code--detect-project-root)))

;;;###autoload
(defun che-code-cleanup-cache ()
  "Clean up old cache files."
  (interactive)
  (che-code-perf-cleanup-cache))

(provide 'che-code-perf)
;;; che-code-perf.el ends here
