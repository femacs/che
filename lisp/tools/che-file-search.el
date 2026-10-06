;;; che-file-search.el --- Owned recursive search transport -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'json)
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

(defun che-file-search--literal-pipe-p (pattern)
  "Return non-nil when bounded Emacs PATTERN contains an unescaped pipe."
  (let ((index 0) (slashes 0) found)
    (while (and (< index (length pattern)) (not found))
      (let ((char (aref pattern index)))
        (cond ((= char ?\\) (cl-incf slashes))
              (t (when (and (= char ?|) (zerop (% slashes 2))) (setq found t))
                 (setq slashes 0))))
      (cl-incf index))
    found))

(defun che-file-search--annotate-pattern (result)
  "Return RESULT with explicit syntax and an honest zero-match explanation."
  (append (list :pattern-syntax "emacs")
          (when (and (null (plist-get result :matches))
                     (che-file-search--literal-pipe-p (plist-get result :pattern)))
            (list :pattern-note
                  "An unescaped | is literal in Emacs regexps. For alternation use \\| (JSON: \\\\|). This result used your exact pattern; zero matches are not proof that the alternatives are absent."))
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
                                                 :object-type 'plist :array-type 'list
                                                 :null-object nil :false-object nil))
                      (result (plist-get packet :result)))
                 (unless (and (zerop (process-exit-status worker))
                              (equal (plist-get packet :status) "ok")
                              (equal (plist-get result (if (eq operation 'grep) :path :directory))
                                     (car arguments))
                              (equal (plist-get result :pattern) (cadr arguments))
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
                   (error "%s" (or (plist-get packet :error) "Invalid search worker result")))
                 (finish (che-file-search--annotate-pattern result) nil))
             (error (finish nil (error-message-string err))))))
      (condition-case err
          (let* ((directory (che-files--safe-path-p (car arguments)))
                 (input
                  (json-encode
                   `((directory . ,directory) (pattern . ,(cadr arguments))
                     (operation . ,(if (eq operation 'grep) "grep" "find"))
                     (contextLines . ,(and (eq operation 'grep) (nth 2 arguments)))
                     (caseFold . ,(if case-fold-search t :json-false))
                     (filePattern . ,(unless (eq operation 'grep) (nth 2 arguments)))
                     (includeIgnored . ,(if (eq t (nth 3 arguments)) t :json-false))
                     (maxFileBytes . ,che-files-max-size)
                     (maxEntries . ,che-files-search-max-entries)
                     (maxBytes . ,che-files-search-max-bytes)
                     (maxMatches . ,che-files-search-max-matches)
                     (ignored . ,(vconcat che-files-search-ignored-directory-names))
                     (denied . ,(vconcat che-files-deny-patterns))))))
            (unless (and (if (eq operation 'grep)
                             (file-regular-p directory)
                           (file-directory-p directory))
                         (<= 2 (length arguments) 4)
                         (stringp (cadr arguments)) (<= (length (cadr arguments)) 1024)
                         (if (eq operation 'grep)
                             (or (null (nth 2 arguments)) (integerp (nth 2 arguments)))
                           (or (null (nth 2 arguments))
                               (and (stringp (nth 2 arguments))
                                    (<= (length (nth 2 arguments)) 1024)))))
              (error "Invalid file search arguments"))
            ;; Only detached request identity is retained by the sentinel.
            (setq arguments (list (copy-sequence directory)
                                  (copy-sequence (cadr arguments))))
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
  "Run PATTERN, PATH and optional context ARGUMENTS in an owned child."
  (if (<= 2 (length arguments) 3)
      (che-file-search-async
       (list (cadr arguments) (car arguments) (nth 2 arguments))
       success failure 'grep)
    (funcall failure "Invalid single-file search arguments")
    nil))

(provide 'che-file-search)
