;;; che-tools-git.el --- Bounded Git inspection for workspace tools -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)

(defun che-tools-git-run (cwd args done)
  "Collect NUL-delimited Git records from CWD for ARGS.
Call DONE once with records and an optional error. Never return partial data."
  (let ((git (che-host-executable-find "git")) chunks proc timer closed)
    (cl-labels
        ((finish (err)
           (unless closed
             (setq closed t)
             (when timer (che-host-timer-cancel timer))
             (when (and err proc) (funcall (plist-get proc :kill)))
             (funcall done (unless err (split-string (apply #'concat (nreverse chunks)) "\0" t)) err))))
      (cond
       ((or (not git) (not (file-directory-p cwd))) (finish "Git workspace unavailable"))
       (t
        (condition-case err
            (setq timer (che-host-timer-after 4 (lambda () (finish "Git inspection timed out")))
                  proc (che-host-spawn
                        (list :cwd cwd :max-output-bytes (* 512 1024)
                              :env '("GIT_TERMINAL_PROMPT=0" "GIT_OPTIONAL_LOCKS=0")
                              :argv (append (list git "-c" "core.fsmonitor=false"
                                                  "-c" "core.untrackedCache=false") args))
                        (lambda (s) (push s chunks)) #'ignore
                        (lambda (code signal)
                          (finish (cond (signal "Git inspection interrupted or too large")
                                        ((not (eql code 0)) (format "Git exited %s" code)))))))
          (error (if closed (signal (car err) (cdr err)) (finish (error-message-string err)))))))
      (list :cancel (lambda () (finish "Git inspection cancelled"))))))

(defun che-tools-git-check (call-id args ctx done)
  "Check tracked changes in CTX with fixed Git arguments for CALL-ID and ARGS."
  (let ((cached (eq t (che-types-alist-get args 'cached))))
    (che-tools-git-run
     (plist-get ctx :cwd)
     (append '("diff" "--check" "--no-ext-diff" "--no-textconv")
             (when cached '("--cached")) '("--" "."))
     (lambda (_output err)
       (funcall done
                (che-tool-result-create
                 :call-id call-id :name "git_check" :ok (not err)
                 :metadata (list (cons 'cached (if cached t :false)))
                 :content (format "git diff --check%s %s"
                                  (if cached " --cached" "")
                                  (if err (concat "failed: " err) "passed"))))))))

(defun che-tools-git-snapshot (cwd root done)
  "Observe the index and working tree below CWD under ROOT."
  (che-tools-git-run
   cwd '("status" "--porcelain=v1" "--no-renames" "-z" "--untracked-files=all"
         "--ignore-submodules=all" "--" ".")
   (lambda (records err)
     (let ((table (make-hash-table :test 'equal)))
       (when (> (length records) 2048) (setq err "Too many changes for a workspace snapshot"))
       (unless err
         (dolist (line records)
           (when (> (length line) 3)
             (let* ((path (file-relative-name (expand-file-name (concat "./" (substring line 3)) root) cwd))
                    (attr (ignore-errors (file-attributes (expand-file-name (concat "./" path) cwd)))))
               (puthash path (list (substring line 0 2) (nth 5 attr) (nth 6 attr)
                                   (nth 7 attr) (nth 10 attr)) table)))))
       (funcall done (if err (list :error err) (list :files table)))))))

(defun che-tools-git-delta (before after)
  "Compare BEFORE and AFTER without attributing concurrent edits to one tool."
  (let ((old (plist-get before :files)) (new (plist-get after :files)) rows)
    (if-let* ((err (or (plist-get before :error) (plist-get after :error))))
        (list (cons 'error err))
      (maphash
       (lambda (path state)
         (unless (equal state (gethash path old))
           (push (list (cons 'path path) (cons 'status (car state))) rows)))
       new)
      (maphash (lambda (path _)
                 (unless (gethash path new)
                   (push (list (cons 'path path) (cons 'status "clean")) rows)))
               old)
      (list (cons 'before_count (hash-table-count old))
            (cons 'after_count (hash-table-count new))
            (cons 'changes (vconcat (sort rows (lambda (a b) (string< (cdar a) (cdar b))))))))))

(provide 'che-tools-git)
;;; che-tools-git.el ends here
