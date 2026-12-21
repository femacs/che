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

(defconst che-tools-fs-max-line-chars 2000
  "Maximum characters emitted for a single line in `read' output.")

(defconst che-tools-fs-image-extensions
  '(("png" . "image/png")
    ("jpg" . "image/jpeg")
    ("jpeg" . "image/jpeg")
    ("gif" . "image/gif")
    ("webp" . "image/webp"))
  "Supported image file extensions mapped to MIME types.")

(defvar che-tools-fs--write-locks (make-hash-table :test 'equal)
  "Per-canonical-path serial write-lock queues (`(:busy bool :queue list)').")

(defun che-tools-fs--with-file-lock (path fn)
  "Run thunk FN holding the serial write lock for canonical PATH.
FN receives a `release-fn' it must invoke once done (synchronously or async).
Uses an iterative trampoline so waiters execute strictly FIFO in O(1) stack
space and callbacks run after `release-fn' completes before the next waiter."
  (let* ((key (condition-case nil (file-truename path) (error (expand-file-name path))))
         (slot (or (gethash key che-tools-fs--write-locks)
                   (let ((s (list :busy nil :draining nil :released nil :queue nil)))
                     (puthash key s che-tools-fs--write-locks)
                     s))))
    (cl-labels
        ((drain ()
           (unless (plist-get slot :draining)
             (plist-put slot :draining t)
             (unwind-protect
                 (let ((keep t))
                   (while keep
                     (let ((q (plist-get slot :queue)))
                       (if (null q)
                           (progn
                             (plist-put slot :busy nil)
                             (plist-put slot :released nil)
                             (setq keep nil))
                         (let ((next (car q))
                               (my-released nil))
                           (plist-put slot :queue (cdr q))
                           (plist-put slot :busy t)
                           (plist-put slot :released nil)
                           (funcall next
                                    (lambda ()
                                      (unless my-released
                                        (setq my-released t)
                                        (plist-put slot :released t)
                                        (unless (plist-get slot :draining)
                                          (drain)))))
                           (unless (plist-get slot :released)
                             (setq keep nil)))))))
               (plist-put slot :draining nil)
               (when (and (plist-get slot :released) (plist-get slot :busy))
                 (if (plist-get slot :queue)
                     (drain)
                   (plist-put slot :busy nil)
                   (plist-put slot :released nil)))))))
      (plist-put slot :queue (append (plist-get slot :queue) (list fn)))
      (unless (plist-get slot :busy)
        (drain)))))

(defun che-tools-fs--with-file-locks (paths fn)
  "Acquire serial write locks for canonical PATHS in sorted order, call FN.
FN receives a single `release-all' callback."
  (let* ((canon (sort (delete-dups
                       (mapcar (lambda (p)
                                 (condition-case nil (file-truename p)
                                   (error (expand-file-name p))))
                               paths))
                      #'string<)))
    (cl-labels
        ((acquire (remaining releases)
           (if (null remaining)
               (funcall fn (lambda ()
                             (dolist (rel releases) (ignore-errors (funcall rel)))))
             (che-tools-fs--with-file-lock
              (car remaining)
              (lambda (rel)
                (acquire (cdr remaining) (cons rel releases)))))))
      (acquire canon nil))))

(defun che-tools-fs--crlf-p (text)
  "Return non-nil when TEXT predominantly uses CRLF line endings."
  (and (stringp text) (string-search "\r\n" text) t))

(defun che-tools-fs--normalize-lf (text)
  "Normalize CRLF line endings in TEXT to LF."
  (if (stringp text) (string-replace "\r\n" "\n" text) ""))

(defun che-tools-fs--restore-eol (text crlf-p)
  "Restore CRLF endings on LF TEXT when CRLF-P is non-nil."
  (if crlf-p (string-replace "\n" "\r\n" text) text))

(defun che-tools-fs--read-binary-base64 (path)
  "Read raw bytes of PATH and return base64 string without line wraps."
  (let ((coding-system-for-read 'no-conversion))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally path)
      (base64-encode-string (buffer-string) t))))

(defun che-tools-fs--truncate-line (line)
  "Truncate LINE exceeding `che-tools-fs-max-line-chars'."
  (if (> (length line) che-tools-fs-max-line-chars)
      (concat (substring line 0 che-tools-fs-max-line-chars) " ... [line truncated]")
    line))

(defun che-tools-fs--unified-diff-snippet (path old-text new-text)
  "Build compact numbered unified diff snippet from OLD-TEXT to NEW-TEXT."
  (let* ((old-lines (che-tools-fs--split-lines (che-tools-fs--normalize-lf old-text)))
         (new-lines (che-tools-fs--split-lines (che-tools-fs--normalize-lf new-text)))
         (prefix 0)
         (olen (length old-lines))
         (nlen (length new-lines)))
    (while (and (< prefix olen) (< prefix nlen)
                (string= (nth prefix old-lines) (nth prefix new-lines)))
      (setq prefix (1+ prefix)))
    (let ((o-end olen) (n-end nlen))
      (while (and (> o-end prefix) (> n-end prefix)
                  (string= (nth (1- o-end) old-lines) (nth (1- n-end) new-lines)))
        (setq o-end (1- o-end) n-end (1- n-end)))
      (let* ((ctx-start (max 0 (- prefix 2)))
             (out (list (format "--- %s\n+++ %s\n@@ -%d,%d +%d,%d @@"
                                path path
                                (1+ ctx-start) (- (min olen (+ o-end 2)) ctx-start)
                                (1+ ctx-start) (- (min nlen (+ n-end 2)) ctx-start)))))
        (cl-loop for i from ctx-start below prefix
                 do (push (format " %s" (nth i old-lines)) out))
        (cl-loop for i from prefix below (min o-end (+ prefix 20))
                 do (push (format "-%s" (nth i old-lines)) out))
        (cl-loop for i from prefix below (min n-end (+ prefix 20))
                 do (push (format "+%s" (nth i new-lines)) out))
        (let ((tail-end (min olen (+ o-end 2))))
          (cl-loop for i from o-end below tail-end
                   do (push (format " %s" (nth i old-lines)) out)))
        (mapconcat #'identity (nreverse out) "\n")))))

(defun che-tools-fs--closest-line-hint (text needle)
  "Find best approximate line number and 3-line surrounding context in TEXT."
  (let* ((first-ln (string-trim (or (car (split-string needle "\n")) "")))
         (tokens (split-string (downcase first-ln) "[^a-z0-9_]+" t))
         (lines (che-tools-fs--split-lines (che-tools-fs--normalize-lf text)))
         (total (length lines))
         (best-score 0)
         (best-idx nil)
         (idx 1))
    (dolist (ln lines)
      (let ((low (downcase ln))
            (score 0))
        (if (and (not (string-empty-p first-ln))
                 (string-search (downcase first-ln) low))
            (setq score (+ 100 (length first-ln)))
          (dolist (tok tokens)
            (when (and (>= (length tok) 2) (string-search tok low))
              (setq score (1+ score)))))
        (when (> score best-score)
          (setq best-score score best-idx idx)))
      (setq idx (1+ idx)))
    (when (and best-idx (> best-score 0))
      (let* ((lo (max 1 (- best-idx 3)))
             (hi (min total (+ best-idx 3)))
             (ctx-lines
              (cl-loop for ln-no from lo to hi
                       collect (format "%s %4d: %s"
                                       (if (= ln-no best-idx) ">>>" "   ")
                                       ln-no
                                       (che-tools-fs--truncate-line (nth (1- ln-no) lines))))))
        (format "Closest match at line %d:\n%s" best-idx (mapconcat #'identity ctx-lines "\n"))))))

(defun che-tools-fs-read (call-id args ctx-plist done-fn)
  "Execute `read' tool for CALL-ID with ARGS and CTX-PLIST."
  (let ((res
         (condition-case err
             (let* ((cwd (plist-get ctx-plist :cwd))
                    (raw-path (che-types-alist-get args 'path))
                    (path (che-tools-fs--resolve-path raw-path cwd))
                    (ext (downcase (or (file-name-extension path) "")))
                    (img-mime (cdr (assoc ext che-tools-fs-image-extensions)))
                    (offset (max 1 (or (che-types-alist-get args 'offset) 1)))
                    (limit (max 1 (min 2000 (or (che-types-alist-get args 'limit) 200)))))
               (cond
                ((not (file-exists-p path))
                 (che-tool-result-create
                  :call-id call-id :name "read" :ok nil
                  :content (format "File not found: %s" path)))
                ((file-directory-p path)
                 (let ((entries (sort (directory-files path nil "^[^.]") #'string<)))
                   (che-tool-result-create
                    :call-id call-id :name "read" :ok t
                    :content (format "Directory %s (%d entries):\n%s"
                                     path (length entries)
                                     (mapconcat #'identity entries "\n")))))
                (img-mime
                 (let* ((b64 (che-tools-fs--read-binary-base64 path))
                        (attrs (file-attributes path))
                        (sz (or (and attrs (nth 7 attrs)) 0))
                        (desc (format "Image file: %s (%s, %d bytes)" path img-mime sz)))
                   (che-tool-result-create
                    :call-id call-id :name "read" :ok t
                    :content desc
                    :parts (list (che-content-part-create :type 'text :text desc)
                                 (che-content-part-create :type 'image :mime img-mime
                                                          :path path :data b64)))))
                (t
                 (let* ((raw (che-host-read-file path))
                        (lines (che-tools-fs--split-lines (che-tools-fs--normalize-lf raw)))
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
                            (prog1 (format "%5d: %s" idx (che-tools-fs--truncate-line ln))
                              (setq idx (1+ idx))))
                          slice "\n")))
                   (che-tool-result-create
                    :call-id call-id :name "read" :ok t
                    :content (format "File: %s (lines %d-%d of %d)\n%s"
                                     path offset (max offset end-idx) total formatted))))))
           (error
            (che-tool-result-create
             :call-id call-id :name "read" :ok nil
             :content (format "read error: %s" (error-message-string err)))))))
    (funcall done-fn res)))

(defun che-tools-fs-write (call-id args ctx-plist done-fn)
  "Execute `write' tool serially under per-path lock for CALL-ID."
  (let ((early-res nil)
        (path nil)
        (content nil))
    (condition-case err
        (let* ((cwd (plist-get ctx-plist :cwd))
               (raw-path (che-types-alist-get args 'path)))
          (setq content (or (che-types-alist-get args 'content) "")
                path (che-tools-fs--resolve-path raw-path cwd)))
      (error
       (setq early-res
             (che-tool-result-create
              :call-id call-id :name "write" :ok nil
              :content (format "write error: %s" (error-message-string err))))))
    (if early-res
        (funcall done-fn early-res)
      (che-tools-fs--with-file-lock
       path
       (lambda (release)
         (let ((res nil))
           (unwind-protect
               (setq res
                     (condition-case err
                         (let* ((existed (file-exists-p path))
                                (old (if existed (che-host-read-file path) ""))
                                (diff-txt (che-tools-fs--unified-diff-snippet path old content))
                                (base-stats (che-tools-fs--diff-stats path (if existed 'update 'create) old content))
                                (stats (plist-put (copy-sequence base-stats) :diff diff-txt)))
                           (che-host-write-file path content)
                           (che-tool-result-create
                            :call-id call-id :name "write" :ok t
                            :diff-stats stats
                            :content (format "%s %s (+%d -%d lines, %d bytes)"
                                             (if existed "Updated" "Created")
                                             path
                                             (plist-get stats :added)
                                             (plist-get stats :removed)
                                             (length content))))
                       (error
                        (che-tool-result-create
                         :call-id call-id :name "write" :ok nil
                         :content (format "write error: %s" (error-message-string err))))))
             (funcall release))
           (funcall done-fn res)))))))

(defun che-tools-fs-edit (call-id args ctx-plist done-fn)
  "Execute `edit' tool serially under per-path lock with CRLF preserve & diff."
  (let ((early-res nil)
        (path nil)
        (old-str nil)
        (new-str nil)
        (replace-all nil))
    (condition-case err
        (let* ((cwd (plist-get ctx-plist :cwd))
               (raw-path (che-types-alist-get args 'path)))
          (setq old-str (che-types-alist-get args 'old_string)
                new-str (or (che-types-alist-get args 'new_string) "")
                replace-all (eq (che-types-alist-get args 'replace_all) t)
                path (che-tools-fs--resolve-path raw-path cwd))
          (cond
           ((not (file-regular-p path))
            (setq early-res
                  (che-tool-result-create
                   :call-id call-id :name "edit" :ok nil
                   :content (format "File does not exist: %s" path))))
           ((or (null old-str) (string-empty-p old-str))
            (setq early-res
                  (che-tool-result-create
                   :call-id call-id :name "edit" :ok nil
                   :content "edit requires non-empty `old_string'")))))
      (error
       (setq early-res
             (che-tool-result-create
              :call-id call-id :name "edit" :ok nil
              :content (format "edit error: %s" (error-message-string err))))))
    (if early-res
        (funcall done-fn early-res)
      (che-tools-fs--with-file-lock
       path
       (lambda (release)
         (let ((res nil))
           (unwind-protect
               (setq res
                     (condition-case err
                         (let* ((orig (che-host-read-file path))
                                (crlf-p (che-tools-fs--crlf-p orig))
                                (norm-orig (che-tools-fs--normalize-lf orig))
                                (norm-old (che-tools-fs--normalize-lf old-str))
                                (norm-new (che-tools-fs--normalize-lf new-str))
                                (count 0)
                                (pos 0))
                           (while (setq pos (string-search norm-old norm-orig pos))
                             (setq count (1+ count)
                                   pos (+ pos (length norm-old))))
                           (cond
                            ((= count 0)
                             (let ((hint (che-tools-fs--closest-line-hint norm-orig norm-old)))
                               (che-tool-result-create
                                :call-id call-id :name "edit" :ok nil
                                :content (format "`old_string' not found in %s%s"
                                                 path
                                                 (if hint (concat "\n" hint) "")))))
                            ((and (> count 1) (not replace-all))
                             (che-tool-result-create
                              :call-id call-id :name "edit" :ok nil
                              :content (format "`old_string' matched %d times in %s; set replace_all=true"
                                               count path)))
                            (t
                             (let* ((updated-lf (if replace-all
                                                    (string-replace norm-old norm-new norm-orig)
                                                  (let ((idx (string-search norm-old norm-orig)))
                                                    (concat (substring norm-orig 0 idx)
                                                            norm-new
                                                            (substring norm-orig (+ idx (length norm-old)))))))
                                    (updated (che-tools-fs--restore-eol updated-lf crlf-p))
                                    (diff-txt (che-tools-fs--unified-diff-snippet path norm-orig updated-lf))
                                    (base-stats (che-tools-fs--diff-stats path 'update orig updated))
                                    (stats (plist-put (copy-sequence base-stats) :diff diff-txt)))
                               (che-host-write-file path updated)
                               (che-tool-result-create
                                :call-id call-id :name "edit" :ok t
                                :diff-stats stats
                                :content (format "Edited %s (%d replacement%s, +%d -%d lines%s)\n%s"
                                                 path count (if (= count 1) "" "s")
                                                 (plist-get stats :added)
                                                 (plist-get stats :removed)
                                                 (if crlf-p ", CRLF preserved" "")
                                                 diff-txt))))))
                       (error
                        (che-tool-result-create
                         :call-id call-id :name "edit" :ok nil
                         :content (format "edit error: %s" (error-message-string err))))))
             (funcall release))
           (funcall done-fn res)))))))

(defun che-tools-fs--hunk-match-at (lines start expected trim-p)
  "Return non-nil when LINES starting at START matches EXPECTED lines."
  (let ((j 0)
        (len (length expected))
        (ok t))
    (while (and ok (< j len))
      (let ((a (nth (+ start j) lines))
            (b (nth j expected)))
        (unless (if trim-p
                    (string= (string-trim a) (string-trim b))
                  (string= a b))
          (setq ok nil)))
      (setq j (1+ j)))
    ok))

(defun che-tools-fs--apply-hunks (orig hunks)
  "Apply list of context/remove/add line HUNKS to ORIG string.
Preserves CRLF/LF endings and falls back to trimmed whitespace matching."
  (let* ((crlf-p (che-tools-fs--crlf-p orig))
         (norm (che-tools-fs--normalize-lf orig))
         (lines (if (string-empty-p norm) nil (split-string norm "\n")))
         (pos 0)
         (out nil))
    (dolist (hunk hunks)
      (let ((expected-old nil)
            (replacement-new nil))
        (dolist (hl hunk)
          (cond
           ((string-prefix-p "-" hl)
            (push (string-trim-right (substring hl 1) "\r") expected-old))
           ((string-prefix-p "+" hl)
            (push (string-trim-right (substring hl 1) "\r") replacement-new))
           ((string-prefix-p " " hl)
            (let ((s (string-trim-right (substring hl 1) "\r")))
              (push s expected-old)
              (push s replacement-new)))))
        (setq expected-old (nreverse expected-old)
              replacement-new (nreverse replacement-new))
        (if (null expected-old)
            (dolist (nl replacement-new) (push nl out))
          (let ((found nil)
                (limit (- (length lines) (length expected-old)))
                (i pos))
            (while (and (not found) (<= i limit))
              (when (che-tools-fs--hunk-match-at lines i expected-old nil)
                (setq found i))
              (setq i (1+ i)))
            ;; Whitespace-trimmed fallback when exact match fails
            (unless found
              (setq i pos)
              (while (and (not found) (<= i limit))
                (when (che-tools-fs--hunk-match-at lines i expected-old t)
                  (setq found i))
                (setq i (1+ i))))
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
    (che-tools-fs--restore-eol (mapconcat #'identity (nreverse out) "\n") crlf-p)))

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
  (let ((early-res nil)
        (cwd nil)
        (ops nil)
        (target-paths nil))
    (condition-case err
        (let* ((resolved-cwd (or (che-types-alist-get args 'cwd)
                                 (plist-get ctx-plist :cwd)))
               (patch (or (che-types-alist-get args 'patch)
                          (che-types-alist-get args 'input)
                          ""))
               (parsed (che-tools-fs--parse-structured-patch patch)))
          (unless parsed
            (error "No valid patch operations found"))
          (setq cwd resolved-cwd
                ops parsed
                target-paths (mapcar (lambda (op)
                                       (che-tools-fs--resolve-path (plist-get op :path) resolved-cwd))
                                     parsed)))
      (error
       (setq early-res
             (che-tool-result-create
              :call-id call-id :name "apply_patch" :ok nil
              :content (format "apply_patch error: %s" (error-message-string err))))))
    (if early-res
        (funcall done-fn early-res)
      ;; Acquire per-path serial write locks across all patch targets in sorted order.
      (che-tools-fs--with-file-locks
       target-paths
       (lambda (release-all)
         (let ((res nil))
           (unwind-protect
               (setq res
                     (condition-case inner-err
                         (let ((staged nil)
                               (file-stats nil)
                               (total-added 0)
                               (total-removed 0)
                               (paths nil))
                           ;; Stage & validate all operations before committing writes.
                           (dolist (op ops)
                             (let* ((kind (plist-get op :op))
                                    (abs (che-tools-fs--resolve-path (plist-get op :path) cwd)))
                               (push abs paths)
                               (pcase kind
                                 ('add
                                  (let* ((new-txt (or (plist-get op :content) ""))
                                         (st (che-tools-fs--diff-stats abs 'create "" new-txt))
                                         (diff-txt (che-tools-fs--unified-diff-snippet abs "" new-txt)))
                                    (setq total-added (+ total-added (plist-get st :added)))
                                    (push (plist-put (copy-sequence (car (plist-get st :files))) :diff diff-txt) file-stats)
                                    (push (list :op 'write :path abs :content new-txt) staged)))
                                 ('delete
                                  (unless (file-regular-p abs)
                                    (error "Cannot delete missing file: %s" abs))
                                  (let* ((old-txt (che-host-read-file abs))
                                         (st (che-tools-fs--diff-stats abs 'delete old-txt ""))
                                         (diff-txt (che-tools-fs--unified-diff-snippet abs old-txt "")))
                                    (setq total-removed (+ total-removed (plist-get st :removed)))
                                    (push (plist-put (copy-sequence (car (plist-get st :files))) :diff diff-txt) file-stats)
                                    (push (list :op 'delete :path abs) staged)))
                                 ('update
                                  (unless (file-regular-p abs)
                                    (error "Cannot patch missing file: %s" abs))
                                  (let* ((old-txt (che-host-read-file abs))
                                         (new-txt (che-tools-fs--apply-hunks old-txt (plist-get op :hunks)))
                                         (st (che-tools-fs--diff-stats abs 'update old-txt new-txt))
                                         (diff-txt (che-tools-fs--unified-diff-snippet abs old-txt new-txt)))
                                    (setq total-added (+ total-added (plist-get st :added))
                                          total-removed (+ total-removed (plist-get st :removed)))
                                    (push (plist-put (copy-sequence (car (plist-get st :files))) :diff diff-txt) file-stats)
                                    (push (list :op 'write :path abs :content new-txt) staged))))))
                           ;; Commit validated writes/deletes.
                           (dolist (act (nreverse staged))
                             (if (eq (plist-get act :op) 'delete)
                                 (delete-file (plist-get act :path))
                               (che-host-write-file (plist-get act :path) (plist-get act :content))))
                           (let* ((uniq-paths (delete-dups (nreverse paths)))
                                  (stats (list :added total-added :removed total-removed
                                               :files (nreverse file-stats))))
                             (che-tool-result-create
                              :call-id call-id :name "apply_patch" :ok t
                              :diff-stats stats
                              :content (format "Applied patch to %d file(s) (+%d -%d lines):\n%s"
                                               (length uniq-paths) total-added total-removed
                                               (mapconcat #'identity uniq-paths "\n")))))
                       (error
                        (che-tool-result-create
                         :call-id call-id :name "apply_patch" :ok nil
                         :content (format "apply_patch error: %s" (error-message-string inner-err))))))
             (funcall release-all))
           (funcall done-fn res)))))))

(provide 'che-tools-fs)
;;; che-tools-fs.el ends here
