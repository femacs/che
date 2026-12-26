;;; che-tools-replace.el --- Preview tracked text replacements -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-policy)
(require 'che-patch)
(require 'che-tools-git)
(require 'che-tools-fs)

(defun che-tools-replace--rules (args)
  "Compile ARGS into longest-first literal replacements."
  (let ((edits (che-types-alist-get args 'edits)) pairs)
    (unless (and (or (listp edits) (vectorp edits)) (<= 1 (length edits) 32))
      (error "Expected edits array of 1 to 32 literal replacements"))
    (mapc (lambda (edit)
            (let ((old (che-types-alist-get edit 'old_string))
                  (new (che-types-alist-get edit 'new_string)))
              (unless (and (stringp old) (<= 1 (length old) 1024)
                           (stringp new) (<= (length new) 4096)
                           (not (string-search "\0" old)) (not (string-search "\0" new))
                           (not (assoc old pairs)))
                (error "Each edit needs a unique nonempty old_string and a string new_string"))
              (push (cons old new) pairs)))
          edits)
    (setq pairs (sort pairs (lambda (a b) (> (length (car a)) (length (car b))))))
    (cons (mapconcat (lambda (pair) (regexp-quote (car pair))) pairs "\\|") pairs)))

(cl-defun che-tools-replace--text (text rules &optional counts probe)
  "Apply RULES to TEXT, updating COUNTS. Return (TEXT . CHANGES).
For PROBE, stop on the first non-identity match without constructing output."
  (let ((case-fold-search nil) (pos 0) (count 0) (size (length text)) (changes 0) chunks)
    (while (string-match (car rules) text pos)
      (let* ((start (match-beginning 0)) (end (match-end 0))
             (key (match-string 0 text))
             (new (cdr (assoc key (cdr rules)))))
        (when counts (puthash key (1+ (gethash key counts 0)) counts))
        (cl-incf count)
        (unless (equal key new)
          (when probe (cl-return-from che-tools-replace--text (cons text 1)))
          (cl-incf changes))
        (cl-incf size (- (length new) (- end start)))
        (when (or (> count 50000) (> size (* 2 1024 1024)))
          (error "Replacement too large. Narrow the selected paths"))
        (unless probe
          (push (substring text pos start) chunks)
          (push new chunks))
        (setq pos end)))
    (cons (if chunks (string-join (nreverse (cons (substring text pos) chunks)) "") text) changes)))

(defun che-tools-replace--readable (path root ctx)
  "Restrict inspection to allowed regular files below ROOT for CTX."
  (and (not (file-symlink-p path))
       (file-regular-p path)
       (string-prefix-p root (file-truename path))
       (che-tools-replace--allowed path root ctx)))

(defun che-tools-replace--allowed (path root ctx)
  "Apply read policy to PATH under ROOT for CTX."
  (eq 'allow
      (plist-get
       (che-policy-evaluate
        (list :tool "read" :args (list (cons 'path path)) :mode 'readonly
              :workspace root :rules (plist-get ctx :policy-rules)))
       :decision)))

(defun che-tools-replace--op (file path rules rename root ctx counts)
  "Prepare an update to FILE at PATH under ROOT, counting RULES in COUNTS.
Use RENAME for filename changes and CTX for file access."
  (let* ((text (che-host-read-file path (* 2 1024 1024)))
         (name (file-name-nondirectory file))
         (new-name (if rename (car (che-tools-replace--text name rules)) name)))
    (if (string-search "\0" text) 'binary
      (let* ((result (che-tools-replace--text text rules counts))
             (move (unless (equal name new-name)
                     (when (or (member (downcase new-name) '("" "." ".." ".git"))
                               (string-match-p "[/\n\r]" new-name)
                               (string-prefix-p "~" new-name))
                       (error "Invalid destination name for %s" file))
                     (expand-file-name new-name (file-name-directory path)))))
        (when (or move (not (equal text (car result))))
          (when (or (and move (or (file-exists-p move) (file-symlink-p move)
                                   (che-host-unsaved-file-p move)
                                   (not (che-tools-replace--allowed move root ctx))
                                   (not (string-prefix-p root (file-truename move)))))
                    (che-host-unsaved-file-p path))
            (error "Unsafe move or unsaved changes: %s" file))
          (let ((digest (che-host-sha256 text)))
            (che-tools-fs--check-observed ctx path digest)
            (list :op 'update :path path :content (car result) :move move
                  :original-hash digest :original-path (file-truename path)
                  :destination (and move (file-truename move))
                  :residual (or (> (cdr (che-tools-replace--text (car result) rules nil t)) 0)
                                (and rename (> (cdr (che-tools-replace--text new-name rules nil t)) 0)))
                  :hits (cdr result))))))))

(defun che-tools-replace-preview (call-id args ctx done)
  "Build an expiring replacement preview for CALL-ID using ARGS, CTX and DONE."
  (let* ((session (plist-get ctx :session))
         (cwd (file-name-as-directory (expand-file-name (or (plist-get ctx :cwd) default-directory))))
         (root (file-truename cwd))
         (rename (che-types-alist-get args 'rename_files :false))
         (paths (che-types-alist-get args 'paths '(".")))
         (counts (make-hash-table :test 'equal))
         (scanned 0) (skipped 0) (bytes 0) (total 0) (hits 0)
         rules ops lines timer task closed)
    (cl-labels
        ((finish (ok msg)
           (unless closed
             (setq closed t)
             (funcall done (che-tool-result-create :call-id call-id :name "replace_preview"
                                                   :ok ok :content msg))))
         (save-plan ()
           (setq ops (nreverse ops))
           (che-patch-paths ops)
           (let* ((id (che-host-uuid "preview"))
                  (totals (mapconcat
                           (lambda (edit)
                             (let* ((key (che-types-alist-get edit 'old_string))
                                    (label (if (> (length key) 48)
                                               (concat (substring key 0 48) "...") key)))
                               (format "%s=%d" (che-host-json-encode label) (gethash key counts 0))))
                           (che-types-alist-get args 'edits) ", "))
                  (report (format "%d tracked files to change, %d text replacements (%d scanned, %d skipped).\nText hits by rule: %s\n%s"
                                  (length ops) hits scanned skipped totals (string-join (nreverse lines) "\n"))))
             (setf (che-session-runtime-meta session)
                   (plist-put (che-session-runtime-meta session) :replace-preview
                              (and ops (list :id id :root root :ops ops :report report :args args))))
             (finish t (concat "Preview only. "
                               (if ops (format "Apply with apply_patch preview_id=%s before the next preview.\n" id)
                                 "Previous preview expired. ")
                               (when (= scanned 0)
                                 "No eligible tracked files were scanned. Cannot verify these paths.\n")
                               report))))
         (scan (files)
           (unless closed
             (condition-case err
                 (let ((n 0))
                   (while (and files (< n 16))
                     (cl-incf n)
                     (let* ((file (pop files))
                            (path (expand-file-name (concat "./" file) cwd))
                            (size (nth 7 (file-attributes path))))
                       (if (or (not (integerp size)) (> size (* 2 1024 1024))
                               (not (che-tools-replace--readable path root ctx)))
                           (cl-incf skipped)
                         (cl-incf bytes size)
                         (when (> bytes (* 32 1024 1024)) (error "Scan exceeds 32 MiB. Narrow paths"))
                         (cl-incf scanned)
                         (when-let* ((op (che-tools-replace--op file path rules (eq rename t) root ctx counts)))
                           (if (eq op 'binary)
                               (progn (cl-decf scanned) (cl-incf skipped))
                             (cl-incf total (string-bytes (plist-get op :content)))
                             (when (or (> total (* 8 1024 1024)) (>= (length ops) 256))
                               (error "Preview exceeds 256 files or 8 MiB. Narrow paths"))
                             (cl-incf hits (plist-get op :hits))
                             (push op ops)
                             (push (format "%d  %s%s" (plist-get op :hits) file
                                           (if-let* ((move (plist-get op :move)))
                                               (concat " -> " (file-relative-name move cwd)) ""))
                                   lines))))))
                   (if files
                       (setq timer (che-host-timer-after 0.001 (lambda () (scan files))))
                     (save-plan)))
               (error (finish nil (error-message-string err)))))))
      (condition-case err
          (progn
            (unless session (error "Replacement previews require a session"))
            (setf (che-session-runtime-meta session)
                  (plist-put (che-session-runtime-meta session) :replace-preview nil))
            (unless (memq rename '(t :false)) (error "rename_files must be boolean"))
            (unless (and (or (listp paths) (vectorp paths)) (<= 1 (length paths) 256)
                         (cl-every (lambda (p) (and (stringp p) (not (string-empty-p p))
                                                    (not (file-name-absolute-p p))
                                                    (not (member ".." (split-string p "/"))))) paths))
              (error "Use relative file or directory paths"))
            (setq rules (che-tools-replace--rules args)
                  task (che-tools-git-run
                        cwd (append '("--literal-pathspecs" "ls-files" "--cached" "-z" "--")
                                    (append paths nil))
                        (lambda (files failure)
                          (cond (failure (finish nil failure))
                                ((> (length files) 4096) (finish nil "Over 4096 files. Narrow paths"))
                                (t (scan files)))))))
        (error (finish nil (error-message-string err))))
      (list :cancel (lambda ()
                      (unless closed
                        (when timer (che-host-timer-cancel timer))
                        (finish nil "Preview cancelled")
                        (when task (funcall (plist-get task :cancel)))))))))

(provide 'che-tools-replace)
;;; che-tools-replace.el ends here
