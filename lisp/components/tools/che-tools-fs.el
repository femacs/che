;;; che-tools-fs.el --- Bounded filesystem read, write, edit, and patch tools -*- lexical-binding: t; -*-

;;; Commentary:
;; Implements `read', `write', `edit', and `apply_patch' atomic tools with
;; line-diff tracking (`diff-stats') for UI telemetry and zero blocking IPC.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)

(defun che-tools-fs--resolve-path (path cwd)
  "Resolve PATH relative to CWD safely."
  (let ((base (or cwd default-directory)))
    (if (and (stringp path) (not (string-empty-p path)))
        (expand-file-name path base)
      (error "Missing path argument"))))

(defun che-tools-fs--split-lines (text)
  "Split TEXT into logical lines without a phantom element after final newline."
  (if (or (null text) (string-empty-p text))
      nil
    (let ((lines (split-string text "\n")))
      (if (and lines (string-suffix-p "\n" text))
          (butlast lines 1)
        lines))))

(defun che-tools-fs--count-lines (text)
  "Count logical lines in TEXT."
  (length (che-tools-fs--split-lines text)))

(defun che-tools-fs--diff-stats (path op old-text new-text)
  "Compute minimal line delta plist for PATH under OP from OLD-TEXT to NEW-TEXT."
  (let* ((old-lines (che-tools-fs--split-lines old-text))
         (new-lines (che-tools-fs--split-lines new-text))
         ;; LCS-lite: trim common prefix and suffix for clean line counts
         (prefix 0))
    (while (and (< prefix (length old-lines))
                (< prefix (length new-lines))
                (string= (nth prefix old-lines) (nth prefix new-lines)))
      (setq prefix (1+ prefix)))
    (let ((o-end (length old-lines))
          (n-end (length new-lines)))
      (while (and (> o-end prefix)
                  (> n-end prefix)
                  (string= (nth (1- o-end) old-lines) (nth (1- n-end) new-lines)))
        (setq o-end (1- o-end)
              n-end (1- n-end)))
      (let ((removed (max 0 (- o-end prefix)))
            (added (max 0 (- n-end prefix))))
        (list :path path :op op :added added :removed removed
              :files (list (list :path path :op op :added added :removed removed)))))))

(defun che-tools-fs-read (call-id args ctx-plist done-fn)
  "Execute `read' tool for CALL-ID with ARGS and CTX-PLIST."
  (condition-case err
      (let* ((cwd (plist-get ctx-plist :cwd))
             (raw-path (che-types-alist-get args 'path))
             (path (che-tools-fs--resolve-path raw-path cwd))
             (offset (max 1 (or (che-types-alist-get args 'offset) 1)))
             (limit (max 1 (min 2000 (or (che-types-alist-get args 'limit) 200)))))
        (cond
         ((not (file-exists-p path))
          (funcall done-fn
                   (che-tool-result-create
                    :call-id call-id :name "read" :ok nil
                    :content (format "File not found: %s" path))))
         ((file-directory-p path)
          (let ((entries (sort (directory-files path nil "^[^.]") #'string<)))
            (funcall done-fn
                     (che-tool-result-create
                      :call-id call-id :name "read" :ok t
                      :content (format "Directory %s (%d entries):\n%s"
                                       path (length entries)
                                       (mapconcat #'identity entries "\n"))))))
         (t
          (let* ((raw (che-host-read-file path))
                 (lines (che-tools-fs--split-lines raw))
                 (total (length lines))
                 (start-idx (1- offset))
                 (end-idx (min total (+ start-idx limit)))
                 (slice (if (>= start-idx total)
                            nil
                          (cl-subseq lines start-idx end-idx)))
                 (idx offset)
                 (formatted
                  (mapconcat
                   (lambda (ln)
                     (prog1 (format "%5d: %s" idx ln)
                       (setq idx (1+ idx))))
                   slice "\n")))
            (funcall done-fn
                     (che-tool-result-create
                      :call-id call-id :name "read" :ok t
                      :content (format "File: %s (lines %d-%d of %d)\n%s"
                                       path offset (max offset end-idx) total formatted)))))))
    (error
     (funcall done-fn
              (che-tool-result-create
               :call-id call-id :name "read" :ok nil
               :content (format "read error: %s" (error-message-string err)))))))

(defun che-tools-fs-write (call-id args ctx-plist done-fn)
  "Execute `write' tool for CALL-ID with ARGS and CTX-PLIST."
  (condition-case err
      (let* ((cwd (plist-get ctx-plist :cwd))
             (raw-path (che-types-alist-get args 'path))
             (content (or (che-types-alist-get args 'content) ""))
             (path (che-tools-fs--resolve-path raw-path cwd))
             (existed (file-exists-p path))
             (old (if existed (che-host-read-file path) ""))
             (stats (che-tools-fs--diff-stats path (if existed 'update 'create) old content)))
        (che-host-write-file path content)
        (funcall done-fn
                 (che-tool-result-create
                  :call-id call-id :name "write" :ok t
                  :diff-stats stats
                  :content (format "%s %s (+%d -%d lines, %d bytes)"
                                   (if existed "Updated" "Created")
                                   path
                                   (plist-get stats :added)
                                   (plist-get stats :removed)
                                   (length content)))))
    (error
     (funcall done-fn
              (che-tool-result-create
               :call-id call-id :name "write" :ok nil
               :content (format "write error: %s" (error-message-string err)))))))

(defun che-tools-fs-edit (call-id args ctx-plist done-fn)
  "Execute `edit' tool for CALL-ID with ARGS and CTX-PLIST."
  (condition-case err
      (let* ((cwd (plist-get ctx-plist :cwd))
             (raw-path (che-types-alist-get args 'path))
             (old-str (che-types-alist-get args 'old_string))
             (new-str (or (che-types-alist-get args 'new_string) ""))
             (replace-all (eq (che-types-alist-get args 'replace_all) t))
             (path (che-tools-fs--resolve-path raw-path cwd)))
        (cond
         ((not (file-regular-p path))
          (funcall done-fn
                   (che-tool-result-create
                    :call-id call-id :name "edit" :ok nil
                    :content (format "File does not exist: %s" path))))
         ((or (null old-str) (string-empty-p old-str))
          (funcall done-fn
                   (che-tool-result-create
                    :call-id call-id :name "edit" :ok nil
                    :content "edit requires non-empty `old_string'")))
         (t
          (let* ((orig (che-host-read-file path))
                 (count 0)
                 (pos 0))
            (while (setq pos (string-search old-str orig pos))
              (setq count (1+ count)
                    pos (+ pos (length old-str))))
            (cond
             ((= count 0)
              (funcall done-fn
                       (che-tool-result-create
                        :call-id call-id :name "edit" :ok nil
                        :content (format "`old_string' not found in %s" path))))
             ((and (> count 1) (not replace-all))
              (funcall done-fn
                       (che-tool-result-create
                        :call-id call-id :name "edit" :ok nil
                        :content (format "`old_string' matched %d times in %s; set replace_all=true"
                                         count path))))
             (t
              (let* ((updated (if replace-all
                                  (string-replace old-str new-str orig)
                                (let ((idx (string-search old-str orig)))
                                  (concat (substring orig 0 idx)
                                          new-str
                                          (substring orig (+ idx (length old-str)))))))
                     (stats (che-tools-fs--diff-stats path 'update orig updated)))
                (che-host-write-file path updated)
                (funcall done-fn
                         (che-tool-result-create
                          :call-id call-id :name "edit" :ok t
                          :diff-stats stats
                          :content (format "Edited %s (%d replacement%s, +%d -%d lines)"
                                           path count (if (= count 1) "" "s")
                                           (plist-get stats :added)
                                           (plist-get stats :removed)))))))))))
    (error
     (funcall done-fn
              (che-tool-result-create
               :call-id call-id :name "edit" :ok nil
               :content (format "edit error: %s" (error-message-string err)))))))

(defun che-tools-fs--apply-hunks (orig hunks)
  "Apply list of context/remove/add line HUNKS to ORIG string.
Each hunk is a list of raw patch lines starting with ` ', `-', or `+'.
Returns updated text or signals an error on context mismatch."
  (let* ((lines (if (string-empty-p orig) nil (split-string orig "\n")))
         (pos 0)
         (out nil))
    (dolist (hunk hunks)
      (let ((expected-old nil)
            (replacement-new nil))
        (dolist (hl hunk)
          (cond
           ((string-prefix-p "-" hl)
            (push (substring hl 1) expected-old))
           ((string-prefix-p "+" hl)
            (push (substring hl 1) replacement-new))
           ((string-prefix-p " " hl)
            (let ((s (substring hl 1)))
              (push s expected-old)
              (push s replacement-new)))))
        (setq expected-old (nreverse expected-old)
              replacement-new (nreverse replacement-new))
        (if (null expected-old)
            (dolist (nl replacement-new) (push nl out))
          ;; Search forward from pos for exact old sequence match.
          (let ((found nil)
                (limit (- (length lines) (length expected-old)))
                (i pos))
            (while (and (not found) (<= i limit))
              (let ((j 0)
                    (ok t))
                (while (and ok (< j (length expected-old)))
                  (unless (string= (nth (+ i j) lines) (nth j expected-old))
                    (setq ok nil))
                  (setq j (1+ j)))
                (when ok (setq found i)))
              (setq i (1+ i)))
            (unless found
              (error "Patch hunk context mismatch near: %s" (car expected-old)))
            (while (< pos found)
              (push (nth pos lines) out)
              (setq pos (1+ pos)))
            (dolist (nl replacement-new)
              (push nl out))
            (setq pos (+ found (length expected-old)))))))
    (while (< pos (length lines))
      (push (nth pos lines) out)
      (setq pos (1+ pos)))
    (mapconcat #'identity (nreverse out) "\n")))

(defun che-tools-fs--parse-structured-patch (patch-text)
  "Parse structured or unified PATCH-TEXT into list of file op plists.
Each op plist has :op (add|update|delete), :path, and :content or :hunks."
  (let ((lines (split-string patch-text "\n"))
        (ops nil)
        (cur nil)
        (cur-hunk nil)
        (add-lines nil))
    (cl-labels
        ((flush-hunk ()
           (when (and cur cur-hunk)
             (plist-put cur :hunks (append (plist-get cur :hunks)
                                           (list (nreverse cur-hunk))))
             (setq cur-hunk nil)))
         (flush-cur ()
           (flush-hunk)
           (when cur
             (when (eq (plist-get cur :op) 'add)
               (plist-put cur :content (mapconcat #'identity (nreverse add-lines) "\n"))
               (setq add-lines nil))
             (push cur ops)
             (setq cur nil))))
      (dolist (ln lines)
        (cond
         ((or (string= ln "*** Begin Patch") (string= ln "*** End Patch"))
          (when (string= ln "*** End Patch") (flush-cur)))
         ((string-prefix-p "*** Add File: " ln)
          (flush-cur)
          (setq cur (list :op 'add :path (string-trim (substring ln 14)))))
         ((string-prefix-p "*** Delete File: " ln)
          (flush-cur)
          (setq cur (list :op 'delete :path (string-trim (substring ln 17)))))
         ((string-prefix-p "*** Update File: " ln)
          (flush-cur)
          (setq cur (list :op 'update :path (string-trim (substring ln 17)) :hunks nil)))
         ((string-prefix-p "--- " ln)
          nil)
         ((string-prefix-p "+++ " ln)
          (let ((p (string-trim (substring ln 4))))
            (when (string-prefix-p "b/" p) (setq p (substring p 2)))
            (unless (and cur (eq (plist-get cur :op) 'update))
              (flush-cur)
              (setq cur (list :op 'update :path p :hunks nil)))))
         ((string-prefix-p "@@" ln)
          (flush-hunk)
          (setq cur-hunk nil))
         ((and cur (eq (plist-get cur :op) 'add))
          (push (if (string-prefix-p "+" ln) (substring ln 1) ln) add-lines))
         ((and cur (eq (plist-get cur :op) 'update)
               (or (string-prefix-p " " ln)
                   (string-prefix-p "-" ln)
                   (string-prefix-p "+" ln)))
          (push ln cur-hunk))))
      (flush-cur)
      (nreverse ops))))

(defun che-tools-fs-apply-patch (call-id args ctx-plist done-fn)
  "Execute `apply_patch' tool for CALL-ID with ARGS and CTX-PLIST."
  (condition-case err
      (let* ((cwd (or (che-types-alist-get args 'cwd)
                      (plist-get ctx-plist :cwd)))
             (patch (or (che-types-alist-get args 'patch)
                        (che-types-alist-get args 'input)
                        ""))
             (ops (che-tools-fs--parse-structured-patch patch))
             (staged nil)
             (file-stats nil)
             (total-added 0)
             (total-removed 0)
             (paths nil))
        (unless ops
          (error "No valid patch operations found"))
        ;; Stage & validate all operations before committing writes.
        (dolist (op ops)
          (let* ((kind (plist-get op :op))
                 (abs (che-tools-fs--resolve-path (plist-get op :path) cwd)))
            (push abs paths)
            (pcase kind
              ('add
               (let* ((new-txt (or (plist-get op :content) ""))
                      (st (che-tools-fs--diff-stats abs 'create "" new-txt)))
                 (setq total-added (+ total-added (plist-get st :added)))
                 (push (car (plist-get st :files)) file-stats)
                 (push (list :op 'write :path abs :content new-txt) staged)))
              ('delete
               (unless (file-regular-p abs)
                 (error "Cannot delete missing file: %s" abs))
               (let* ((old-txt (che-host-read-file abs))
                      (st (che-tools-fs--diff-stats abs 'delete old-txt "")))
                 (setq total-removed (+ total-removed (plist-get st :removed)))
                 (push (car (plist-get st :files)) file-stats)
                 (push (list :op 'delete :path abs) staged)))
              ('update
               (unless (file-regular-p abs)
                 (error "Cannot patch missing file: %s" abs))
               (let* ((old-txt (che-host-read-file abs))
                      (new-txt (che-tools-fs--apply-hunks old-txt (plist-get op :hunks)))
                      (st (che-tools-fs--diff-stats abs 'update old-txt new-txt)))
                 (setq total-added (+ total-added (plist-get st :added))
                       total-removed (+ total-removed (plist-get st :removed)))
                 (push (car (plist-get st :files)) file-stats)
                 (push (list :op 'write :path abs :content new-txt) staged))))))
        ;; Commit validated writes/deletes.
        (dolist (act (nreverse staged))
          (if (eq (plist-get act :op) 'delete)
              (delete-file (plist-get act :path))
            (che-host-write-file (plist-get act :path) (plist-get act :content))))
        (let* ((uniq-paths (delete-dups (nreverse paths)))
               (stats (list :added total-added :removed total-removed
                            :files (nreverse file-stats))))
          (funcall done-fn
                   (che-tool-result-create
                    :call-id call-id :name "apply_patch" :ok t
                    :diff-stats stats
                    :content (format "Applied patch to %d file(s) (+%d -%d lines):\n%s"
                                     (length uniq-paths) total-added total-removed
                                     (mapconcat #'identity uniq-paths "\n"))))))
    (error
     (funcall done-fn
              (che-tool-result-create
               :call-id call-id :name "apply_patch" :ok nil
               :content (format "apply_patch error: %s" (error-message-string err)))))))

(provide 'che-tools-fs)
;;; che-tools-fs.el ends here
