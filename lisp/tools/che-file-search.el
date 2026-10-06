;;; che-file-search.el --- Owned recursive search transport -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'json)
(require 'che-search-query)
(declare-function che-files--safe-path-p "che-files" (path))
(defvar che-files-max-size)
(defvar che-files-search-max-entries)
(defvar che-files-search-max-bytes)
(defvar che-files-search-max-matches)
(defvar che-files-search-ignored-directory-names)
(defvar che-files-deny-patterns)

(defconst che-file-search-worker-file
  (expand-file-name "che-file-search-worker.el"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defcustom che-file-search-timeout 25
  "Seconds before an owned content-search child is retired."
  :type 'number :group 'che-files)

(defconst che-file-search--result-fields
  '((:terms . "terms") (:match . "match") (:path . "path")
    (:directory . "directory") (:filename-suffix . "filename-suffix")
    (:match-count . "match-count") (:truncated . "truncated")
    (:limit-reason . "limit-reason") (:matches . "matches")
    (:context-lines . "context-lines") (:result-bytes . "result-bytes")
    (:skipped-files . "skipped-files") (:visited-entries . "visited-entries")
    (:scanned-files . "scanned-files") (:scanned-bytes . "scanned-bytes")
    (:ignored-directory-names . "ignored-directory-names")))

(defconst che-file-search--hit-fields
  '((:line-num . "line-num") (:content . "content")
    (:match-start . "match-start") (:match-end . "match-end")
    (:context-before . "context-before") (:context-after . "context-after")))

(defun che-file-search--project-object (object fields)
  "Project typed JSON OBJECT through closed FIELDS without guessing containers."
  (unless (hash-table-p object) (error "Search result must be a JSON object"))
  (maphash (lambda (key _value)
             (unless (cl-find key fields :key #'cdr :test #'equal)
               (error "Unknown search result field"))) object)
  (let (result)
    (dolist (field fields)
      (let ((value (gethash (cdr field) object :missing)))
        (unless (eq value :missing)
          (setq result (append result (list (car field) value))))))
    result))

(defun che-file-search--result-from-json (object operation)
  "Detach typed OBJECT for OPERATION, preserving false, null and empty arrays."
  (let* ((result (che-file-search--project-object object che-file-search--result-fields))
         (matches (plist-get result :matches)))
    (unless (and (vectorp matches)
                 (vectorp (plist-get result :terms))
                 (vectorp (plist-get result :ignored-directory-names))
                 (integerp (plist-get result :match-count))
                 (= (plist-get result :match-count) (length matches))
                 (memq (plist-get result :truncated) '(t :json-false))
                 (or (stringp (plist-get result :limit-reason))
                     (eq (plist-get result :limit-reason) :json-null)))
      (error "Invalid typed search result"))
    (setf (plist-get result :terms) (append (plist-get result :terms) nil)
          (plist-get result :ignored-directory-names)
          (append (plist-get result :ignored-directory-names) nil)
          (plist-get result :matches)
          (if (eq operation 'grep)
              (mapcar (lambda (hit)
                        (che-file-search--project-object hit che-file-search--hit-fields))
                      (append matches nil))
            (append matches nil)))
    result))

(defun che-file-search-async (arguments success failure &optional operation)
  "Search ARGUMENTS in one cancellable child, returning its owned handle.
Private OPERATION is `grep' for a single file; otherwise search a directory."
  (let ((match-limit che-files-search-max-matches)
        process stderr timer done chunks (bytes 0))
    (cl-labels
        ((retire ()
           (when (timerp timer) (cancel-timer timer))
           (when (and (processp process) (process-live-p process)) (delete-process process))
           (when (and (processp stderr) (process-live-p stderr)) (delete-process stderr))
           (setq chunks nil))
         (finish (result error-text)
           (unless done
             (setq done t)
             (retire)
             (if result (funcall success result) (funcall failure error-text))))
         (settle (worker)
           (condition-case err
               (let* ((packet (json-parse-string (apply #'concat (nreverse chunks))
                                                 :object-type 'hash-table :array-type 'array
                                                 :null-object :json-null :false-object :json-false))
                      (_ (unless (and (hash-table-p packet)
                                      (zerop (process-exit-status worker))
                                      (equal (gethash "status" packet) "ok"))
                           (error "%s" (if (and (hash-table-p packet)
                                                 (stringp (gethash "error" packet)))
                                            (gethash "error" packet)
                                          "Invalid search worker packet"))))
                      (result (che-file-search--result-from-json
                               (gethash "result" packet) operation)))
                 (unless (and (zerop (process-exit-status worker))
                              (equal (gethash "status" packet) "ok")
                              (equal (plist-get result (if (eq operation 'grep) :path :directory))
                                     (car arguments))
                              (equal (plist-get result :match) (plist-get (cadr arguments) :match))
                              (equal (che-search-query-normalize
                                      (plist-get result :terms) (plist-get result :match))
                                     (cadr arguments))
                              (listp (plist-get result :matches))
                              (cl-every (lambda (path)
                                          (if (eq operation 'grep)
                                              (and (listp path)
                                                   (integerp (plist-get path :line-num))
                                                   (> (plist-get path :line-num) 0)
                                                   (cl-every
                                                    (lambda (key) (stringp (plist-get path key)))
                                                    '(:content :context-before :context-after)))
                                            (and (stringp path) (<= (length path) 4096))))
                                        (plist-get result :matches))
                              (<= (length (plist-get result :matches))
                                  match-limit))
                   (error "%s" "Invalid search worker result"))
                 (finish result nil))
             (error (finish nil (error-message-string err))))))
      (condition-case err
          (let* ((directory (che-files--safe-path-p (car arguments)))
                 (query (che-search-query-normalize
                         (cadr arguments) (nth (if (eq operation 'grep) 3 4) arguments)))
                 (input
                  (json-encode
                   `((directory . ,directory) (terms . ,(plist-get query :terms))
                     (match . ,(plist-get query :match))
                     (operation . ,(if (eq operation 'grep) "grep" "find"))
                     (contextLines . ,(and (eq operation 'grep) (nth 2 arguments)))
                     (filenameSuffix . ,(unless (eq operation 'grep) (nth 2 arguments)))
                     (includeIgnored . ,(if (eq t (nth 3 arguments)) t :json-false))
                     (maxFileBytes . ,che-files-max-size)
                     (maxEntries . ,che-files-search-max-entries)
                     (maxBytes . ,che-files-search-max-bytes)
                     (maxMatches . ,che-files-search-max-matches)
                     (ignored . ,(vconcat che-files-search-ignored-directory-names))
                     (denied . ,(vconcat che-files-deny-patterns))))))
            (unless (file-exists-p directory)
              (error "Search path does not exist: %s. Use files_list on its parent to discover the actual filename" directory))
            (unless (if (eq operation 'grep)
                        (file-regular-p directory)
                      (file-directory-p directory))
              (error "%s" (if (eq operation 'grep)
                              "files_grep requires one regular file; use files_find for a directory"
                            "files_find requires a directory; use files_grep for one file")))
            (unless (and
                         (<= 2 (length arguments) (if (eq operation 'grep) 4 5))
                         (if (eq operation 'grep)
                             (or (null (nth 2 arguments)) (integerp (nth 2 arguments)))
                           (or (null (nth 2 arguments))
                               (and (stringp (nth 2 arguments))
                                    (<= 1 (length (nth 2 arguments)) 1024)))))
              (error "Invalid file search arguments"))
            ;; Only detached request identity is retained by the sentinel.
            (setq arguments (list (copy-sequence directory)
                                  query))
            (unless (<= (string-bytes input) 16384) (error "Search input exceeds bound"))
            (setq stderr (make-pipe-process :name "che-file-search-stderr"
                                            :noquery t :filter #'ignore))
            (setq process
                  (make-process
                   :name "che-file-search" :noquery t :connection-type 'pipe
                   :coding 'utf-8-unix :stderr stderr
                   :command (list (expand-file-name invocation-name invocation-directory)
                                  "-Q" "--batch" "-l" che-file-search-worker-file
                                  "--che-file-search-worker")
                   :filter (lambda (_worker chunk)
                             (unless done
                               (cl-incf bytes (string-bytes chunk))
                               (if (> bytes 1048576)
                                   (finish nil "Search worker output exceeds bound")
                                 (push chunk chunks))))
                   :sentinel (lambda (worker _event)
                               (when (and (not done) (memq (process-status worker) '(exit signal)))
                                 (settle worker)))))
            (process-send-string process input)
            (process-send-eof process)
            (unless done
              (setq timer (run-at-time che-file-search-timeout nil
                                       (lambda () (finish nil "File search timed out; narrow its scope"))))))
        (error (finish nil (error-message-string err))))
      (list :cancel (lambda () (unless done (setq done t) (retire)))
            :process process))))

(defun che-file-grep-async (arguments success failure)
  "Run literal TERMS, PATH, optional context and match ARGUMENTS in a child."
  (if (<= 2 (length arguments) 4)
      (che-file-search-async
       (list (cadr arguments) (car arguments) (nth 2 arguments) (nth 3 arguments))
       success failure 'grep)
    (funcall failure "Invalid single-file search arguments")
    nil))

(provide 'che-file-search)
