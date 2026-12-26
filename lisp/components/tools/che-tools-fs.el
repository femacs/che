;;; che-tools-fs.el --- Bounded filesystem read, write, edit, and patch tools -*- lexical-binding: t; -*-

;;; Commentary:
;; Implements `read', `write', `edit', and `apply_patch' atomic tools with
;; line-diff tracking (`diff-stats') for UI telemetry and zero blocking IPC.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-patch)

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
    (let (releases waiting)
      (cl-labels
          ((advance ()
             ;; An uncontended lock invokes its callback inline. Trampoline
             ;; those callbacks so a large patch does not grow the stack.
             (while (and canon (not waiting))
               (setq waiting t)
               (let ((inline t))
                 (che-tools-fs--with-file-lock
                  (pop canon)
                  (lambda (release)
                    (push release releases)
                    (setq waiting nil)
                    (unless inline (advance))))
                 (setq inline nil)))
             (unless waiting
               (funcall fn (lambda ()
                             (dolist (rel releases) (ignore-errors (funcall rel))))))))
        (advance)))))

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

(defun che-tools-fs--diff-stats (path op old-text new-text)
  "Compute line changes and a bounded review for PATH from OLD-TEXT to NEW-TEXT.
Resynchronize nearby changes with bounded lookahead, avoiding repeated
linear list traversal on large files."
  (let* ((a (vconcat (che-tools-fs--split-lines (che-tools-fs--normalize-lf old-text))))
         (b (vconcat (che-tools-fs--split-lines (che-tools-fs--normalize-lf new-text))))
         (n (length a)) (m (length b)) (i 0) (j 0) (added 0) (removed 0)
         (budget 80) chunks)
    (while (and (> n 0) (> m 0) (equal (aref a (1- n)) (aref b (1- m))))
      (cl-decf n) (cl-decf m))
    (while (or (< i n) (< j m))
      (if (and (< i n) (< j m) (equal (aref a i) (aref b j)))
          (progn (cl-incf i) (cl-incf j))
        (let ((x i) (y j) (d 1) found)
          (while (and (< i n) (< j m) (<= d 32) (not found))
            (cond
             ((and (< (+ i d) n) (equal (aref a (+ i d)) (aref b j)))
              (cl-incf i d) (setq found t))
             ((and (< (+ j d) m) (equal (aref a i) (aref b (+ j d))))
              (cl-incf j d) (setq found t))
             ((and (< (+ i d) n) (< (+ j d) m)
                   (equal (aref a (+ i d)) (aref b (+ j d))))
              (cl-incf i d) (cl-incf j d) (setq found t)))
            (cl-incf d))
          (unless found (setq i n j m))
          (cl-incf removed (- i x))
          (cl-incf added (- j y))
          (when (> budget 0)
            (push (format "@@ -%d,%d +%d,%d @@"
                          (if (= i x) x (1+ x)) (- i x)
                          (if (= j y) y (1+ y)) (- j y)) chunks)
            (cl-loop for k from x below i while (> budget 0) do
                     (push (concat "-" (che-tools-fs--truncate-line (aref a k))) chunks)
                     (cl-decf budget))
            (cl-loop for k from y below j while (> budget 0) do
                     (push (concat "+" (che-tools-fs--truncate-line (aref b k))) chunks)
                     (cl-decf budget))))))
    (when (> (+ added removed) 80) (push "[diff truncated]" chunks))
    (when (and (null chunks) (not (equal old-text new-text)))
      (push "[line endings changed]" chunks))
    (let* ((diff (format "--- %s\n+++ %s\n%s" path path (string-join (nreverse chunks) "\n")))
           (item (list :path path :op op :added added :removed removed :diff diff)))
      (append item (list :files (list item))))))

(defun che-tools-fs--snapshots (ctx)
  "Return the session's in-memory observed file hashes for CTX."
  (when-let* ((session (plist-get ctx :session)))
    (or (plist-get (che-session-runtime-meta session) :observed-files)
        (let ((table (make-hash-table :test 'equal)))
          (setf (che-session-runtime-meta session)
                (plist-put (che-session-runtime-meta session) :observed-files table))
          table))))

(defun che-tools-fs--observe (ctx path text)
  "Record TEXT or an observed deletion for PATH in CTX."
  (when-let* ((table (che-tools-fs--snapshots ctx)))
    (puthash (file-truename path) (if text (che-host-sha256 text) 'absent) table)))

(defun che-tools-fs--check-observed (ctx path digest)
  "Reject a changed DIGEST for an observed PATH in CTX."
  (let* ((table (che-tools-fs--snapshots ctx))
         (seen (and table (gethash (file-truename path) table))))
    (when (and seen (not (equal seen digest)))
      (error "File changed since last read: %s. Read it again before editing" path))))

(defun che-tools-fs--original (ctx path)
  "Read PATH for mutation, rejecting changes since the session observed it."
  (when (che-host-unsaved-file-p path)
    (error "Unsaved editor changes in %s; resolve them before editing" path))
  (when (or (file-symlink-p path)
            (and (file-exists-p path) (not (file-regular-p path))))
    (error "Expected a regular file: %s" path))
  (let ((text (when (file-exists-p path) (che-host-read-file path))))
    (che-tools-fs--check-observed ctx path (if text (che-host-sha256 text) 'absent))
    (when (and text (string-search "\0" text)) (error "Binary file: %s" path))
    text))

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
                   (che-tools-fs--observe ctx-plist path raw)
                   (che-tool-result-create
                    :call-id call-id :name "read" :ok t
                    :content (format "File: %s (lines %d-%d of %d)\n%s"
                                     path offset (max offset end-idx) total formatted))))))
           (error
            (che-tool-result-create
             :call-id call-id :name "read" :ok nil
             :content (format "read error: %s" (error-message-string err)))))))
    (funcall done-fn res)))

(defun che-tools-fs--edit-text (text args)
  "Resolve every edit in ARGS against the original TEXT before changing it."
  (let* ((original (che-tools-fs--normalize-lf text))
         (batch (che-types-alist-get args 'edits :missing))
         (single (eq batch :missing))
         (edits (if single (list args) (and (or (vectorp batch) (listp batch))
                                            (append batch nil))))
         (cursor 0) spans parts)
    (unless (and edits (<= (length edits) 256)) (error "Expected 1 to 256 edits"))
    (when (and (not single)
               (cl-some (lambda (k) (not (eq (che-types-alist-get args k :missing) :missing)))
                        '(old_string new_string replace_all)))
      (error "Use either edits or a single replacement"))
    (dolist (edit edits)
      (let ((old (che-types-alist-get edit 'old_string))
            (new (che-types-alist-get edit 'new_string))
            (all (eq (che-types-alist-get edit 'replace_all) t))
            (count 0) (start 0) pos)
        (unless (and (stringp old) (not (string-empty-p old)) (stringp new))
          (error "Expected non-empty old_string and explicit new_string"))
        (setq old (che-tools-fs--normalize-lf old)
              new (che-tools-fs--normalize-lf new))
        (when (equal old new) (error "Identical old_string and new_string"))
        (while (setq pos (string-search old original start))
          (when (and (> count 0) (not all))
            (error "Ambiguous old_string; supply more context or set replace_all=true"))
          (push (list pos (+ pos (length old)) new) spans)
          (setq start (+ pos (if all (length old) 1)))
          (cl-incf count))
        (when (zerop count)
          (error "old_string not found\n%s" (or (che-tools-fs--closest-line-hint original old) "")))))
    (setq spans (sort spans (lambda (a b) (< (car a) (car b)))))
    (dolist (span spans)
      (when (< (car span) cursor) (error "Overlapping edits; combine them into one replacement"))
      (push (substring original cursor (car span)) parts)
      (push (nth 2 span) parts)
      (setq cursor (nth 1 span)))
    (push (substring original cursor) parts)
    (che-tools-fs--restore-eol (string-join (nreverse parts) "") (che-tools-fs--crlf-p text))))

(defun che-tools-fs--locked (name call-id paths fn done-fn)
  "Run FN under locks on PATHS and finish NAME for CALL-ID via DONE-FN once."
  (che-tools-fs--with-file-locks
   paths
   (lambda (release)
     (let ((result
            (unwind-protect
                (condition-case err (funcall fn)
                  (error (che-tool-result-create
                          :call-id call-id :name name :ok nil
                          :content (format "%s error: %s" name (error-message-string err)))))
              (funcall release))))
       (funcall done-fn result)))))

(defun che-tools-fs--replace (name call-id args ctx done-fn)
  "Handle NAME on one file for CALL-ID using ARGS, CTX and DONE-FN."
  (let ((path (condition-case err
                  (che-tools-fs--resolve-path (che-types-alist-get args 'path) (plist-get ctx :cwd))
                (error (funcall done-fn (che-tool-result-create
                                         :call-id call-id :name name :ok nil
                                         :content (error-message-string err)))
                       nil))))
    (when path
      (che-tools-fs--locked
       name call-id (list path)
       (lambda ()
         (let* ((old (che-tools-fs--original ctx path))
                (edit (equal name "edit"))
                (new (if edit
                         (che-tools-fs--edit-text (or old (error "Missing file: %s" path)) args)
                       (che-types-alist-get args 'content))))
           (unless (stringp new) (error "Expected explicit string content"))
           (let ((stats (che-tools-fs--diff-stats path (if old 'update 'create) (or old "") new)))
             (unless (equal old new) (che-host-write-file path new (and old (file-modes path))))
             (che-tools-fs--observe ctx path new)
             (che-tool-result-create
              :call-id call-id :name name :ok t :diff-stats stats
              :content (format "%s %s (+%d -%d lines%s)\n%s"
                               (cond (edit "Edited") (old "Updated") (t "Created")) path
                               (plist-get stats :added) (plist-get stats :removed)
                               (if (che-tools-fs--crlf-p new) ", CRLF preserved" "")
                               (plist-get stats :diff))))))
       done-fn))))

(defun che-tools-fs-write (call-id args ctx done-fn)
  "Write a file for CALL-ID with ARGS, CTX and DONE-FN."
  (che-tools-fs--replace "write" call-id args ctx done-fn))

(defun che-tools-fs-edit (call-id args ctx done-fn)
  "Edit a file for CALL-ID with ARGS, CTX and DONE-FN."
  (che-tools-fs--replace "edit" call-id args ctx done-fn))

(defun che-tools-fs--locate (lines pos expected hunk)
  "Find EXPECTED in LINES at or after POS, respecting HUNK constraints."
  (let* ((anchor (plist-get hunk :anchor))
         (fixed (plist-get hunk :start))
         (limit (- (length lines) (length expected)))
         (eof (or (plist-get hunk :eof) (plist-get hunk :no-old-newline)
                  (plist-get hunk :no-newline)))
         found)
    (when anchor
      (let ((at (cl-position anchor lines :start pos :test #'equal)))
        (unless at (error "Patch anchor not found: %s" anchor))
        (setq pos (1+ at))))
    (when (and fixed (or (< fixed pos) (> fixed limit)))
      (error "Patch range outside file or out of order"))
    (when (and (null expected) (not fixed))
      (setq fixed (if anchor pos (length lines))))
    (dolist (trim (if fixed '(nil) '(nil t)))
      (unless found
        (let ((i (or fixed (and eof limit) pos))
              (end (or fixed limit)))
          (while (and (>= i pos) (<= i end))
            (when (and (or (not eof) (= i limit))
                       (cl-loop for s in expected for j from i
                                always (if trim
                                           (equal (string-trim s) (string-trim (aref lines j)))
                                         (equal s (aref lines j)))))
              (when found (error "Ambiguous hunk near %s; add context or an @@ anchor" (car expected)))
              (setq found i))
            (cl-incf i)))))
    (or found (error "Patch context mismatch near: %s" (car expected)))))

(defun che-tools-fs--apply-hunks (orig hunks)
  "Apply ordered HUNKS to ORIG, retaining untouched whitespace and line endings."
  (let* ((lines (vconcat (che-tools-fs--split-lines (che-tools-fs--normalize-lf orig))))
         (newline (or (string-empty-p orig) (string-suffix-p "\n" orig)))
         (pos 0) out)
    (dolist (hunk hunks)
      (let* ((body (plist-get hunk :lines))
             (expected (cl-loop for l in body unless (string-prefix-p "+" l)
                                collect (substring l 1)))
             (at (che-tools-fs--locate lines pos expected hunk)))
        (while (< pos at) (push (aref lines pos) out) (cl-incf pos))
        (dolist (l body)
          (pcase (aref l 0)
            (?+ (push (substring l 1) out))
            (?- (cl-incf pos))
            (?\s (push (aref lines pos) out) (cl-incf pos))))
        (when (= pos (length lines))
          (when (and (plist-get hunk :no-old-newline) (string-suffix-p "\n" orig))
            (error "Patch expects no final newline"))
          (when (plist-get hunk :start) (setq newline t))
          (when (plist-get hunk :no-newline) (setq newline nil)))))
    (while (< pos (length lines)) (push (aref lines pos) out) (cl-incf pos))
    (che-tools-fs--restore-eol
     (concat (string-join (nreverse out) "\n") (if (and out newline) "\n" ""))
     (che-tools-fs--crlf-p orig))))

(defun che-tools-fs--stage (op ctx)
  "Validate OP against CTX and prepare reversible writes, without touching disk."
  (let* ((path (plist-get op :path))
         (move (plist-get op :move))
         (kind (plist-get op :op))
         (old (che-tools-fs--original ctx path))
         (mode (and old (file-modes path)))
         (hunks (plist-get op :hunks)))
    (if (eq kind 'add)
        (when old (error "Cannot add existing file: %s" path))
      (unless old (error "Missing file: %s" path)))
    (when-let* ((digest (plist-get op :original-hash)))
      (unless (and (equal digest (che-host-sha256 old))
                   (equal (file-truename path) (plist-get op :original-path))
                   (or (not move) (equal (file-truename move) (plist-get op :destination))))
        (error "File changed since preview: %s. Preview again" path)))
    (when (and move (che-tools-fs--original ctx move))
      (error "Move destination already exists: %s" move))
    (let ((new (cond ((plist-get op :original-hash) (plist-get op :content))
                     (hunks (che-tools-fs--apply-hunks (or old "") hunks))
                     ((eq kind 'delete) nil)
                     ((eq kind 'add) (plist-get op :content))
                     (t old))))
      (when (eq kind 'delete)
        (when (and new (not (string-empty-p new)))
          (error "Delete hunk does not remove the entire file: %s" path))
        (setq new nil))
      (when (and (not move) (equal old new)) (error "Patch makes no change to %s" path))
      (if move
          (list (list :path move :old nil :new new :mode mode :op 'create)
                (list :path path :old old :new nil :mode mode :op 'delete))
        (list (list :path path :old old :new new :mode mode
                    :op (if (eq kind 'add) 'create kind)))))))

(defun che-tools-fs--install (change reverse-p)
  "Install CHANGE or restore the original if REVERSE-P, detecting new edits."
  (let* ((path (plist-get change :path))
         (before (plist-get change (if reverse-p :new :old)))
         (after (plist-get change (if reverse-p :old :new))))
    (unless (equal before (che-tools-fs--original nil path))
      (error "File changed during patch: %s" path))
    (if after (che-host-write-file path after (plist-get change :mode))
      (delete-file path))))

(defun che-tools-fs--commit-changes (changes ctx &optional verify)
  "Commit CHANGES for CTX and optionally VERIFY on disk before releasing locks.
Compensate completed writes on an I/O error."
  (let (applied failures)
    (condition-case err
        (progn
          (dolist (change changes)
            (che-tools-fs--install change nil)
            (push change applied))
          (when verify
            (dolist (change changes)
              (let ((path (plist-get change :path)))
                (unless (equal (che-tools-fs--original nil path) (plist-get change :new))
                  (error "Read-back differs from preview: %s" path))))))
      ((error quit)
       (dolist (change applied)
         (condition-case rollback
             (che-tools-fs--install change t)
           (error (push (error-message-string rollback) failures))))
       (if failures
           (error "%s. Incomplete rollback: %s" (error-message-string err)
                  (string-join failures ", "))
         (signal (car err) (cdr err)))))
    (dolist (change changes)
      (che-tools-fs--observe ctx (plist-get change :path) (plist-get change :new)))))

(defun che-tools-fs--patch-result (call-id ops ctx preview &optional reviewed)
  "Prepare OPS for CALL-ID in CTX, previewing diffs when PREVIEW is set.
For a REVIEWED replacement, verify the writes and return a short receipt."
  (let* ((changes (apply #'append (mapcar (lambda (op) (che-tools-fs--stage op ctx)) ops)))
         (added 0) (removed 0) files)
    (dolist (c changes)
      (let ((stats (che-tools-fs--diff-stats (plist-get c :path) (plist-get c :op)
                                             (or (plist-get c :old) "") (or (plist-get c :new) ""))))
        (cl-incf added (plist-get stats :added))
        (cl-incf removed (plist-get stats :removed))
        (push (car (plist-get stats :files)) files)))
    (setq files (nreverse files))
    (if preview
        (dolist (change changes)
          (che-tools-fs--observe ctx (plist-get change :path) (plist-get change :old)))
      (che-tools-fs--commit-changes changes ctx reviewed))
    (che-tool-result-create
     :call-id call-id :name "apply_patch" :ok t
     :diff-stats (unless preview (list :added added :removed removed :files files))
     :content (format "%s %d file(s) (+%d -%d lines):\n%s"
                      (if preview "Preview only, no writes:" "Applied patch to")
                      (length changes) added removed
                      (if reviewed
                          (format "Read-back matches the preview on all changed paths. %d of %d changed files still match an old literal (case-sensitive, including basenames if requested)."
                                  (cl-count-if (lambda (op) (plist-get op :residual)) ops)
                                  (length ops))
                        (mapconcat (lambda (f) (format "%s %s\n%s" (plist-get f :op)
                                                       (plist-get f :path) (plist-get f :diff)))
                                   files "\n"))))))

(defun che-tools-fs-apply-patch (call-id args ctx done-fn)
  "Validate and apply patch ARGS for CALL-ID in CTX, calling DONE-FN once."
  (let (ops paths (preview (che-types-alist-get args 'dry_run :false)))
    (condition-case err
        (progn
          (unless (memq preview '(t :false nil)) (error "dry_run must be a boolean"))
          (setq ops (che-patch-from-args args (plist-get ctx :cwd) (plist-get ctx :session))
                paths (che-patch-paths ops)))
      (error (funcall done-fn (che-tool-result-create
                               :call-id call-id :name "apply_patch" :ok nil
                               :content (format "apply_patch error: %s" (error-message-string err))))))
    (when paths
      (che-tools-fs--locked "apply_patch" call-id paths
                            (lambda ()
                              (let ((id (che-types-alist-get args 'preview_id)))
                                (when id (che-patch-preview (plist-get ctx :session) id))
                                (prog1 (che-tools-fs--patch-result
                                        call-id ops ctx (eq preview t) (and id (not (eq preview t))))
                                  (when (and id (not (eq preview t)))
                                    (plist-put (che-session-runtime-meta (plist-get ctx :session))
                                               :replace-preview nil)))))
                            done-fn))))

(provide 'che-tools-fs)
;;; che-tools-fs.el ends here
