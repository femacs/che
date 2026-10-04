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

(defun che-file-search-async (arguments success failure)
  "Search ARGUMENTS in one cancellable child, returning its owned handle."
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
                              (equal (plist-get result :directory) (car arguments))
                              (equal (plist-get result :pattern) (cadr arguments))
                              (listp (plist-get result :matches))
                              (cl-every (lambda (path)
                                          (and (stringp path) (<= (length path) 4096)))
                                        (plist-get result :matches))
                              (<= (length (plist-get result :matches))
                                  match-limit))
                   (error "%s" (or (plist-get packet :error) "Invalid search worker result")))
                 (finish result nil))
             (error (finish nil (error-message-string err))))))
      (condition-case err
          (let* ((directory (che-files--safe-path-p (car arguments)))
                 (input
                  (json-encode
                   `((directory . ,directory) (pattern . ,(cadr arguments))
                     (filePattern . ,(nth 2 arguments))
                     (includeIgnored . ,(if (eq t (nth 3 arguments)) t :json-false))
                     (maxFileBytes . ,che-files-max-size)
                     (maxEntries . ,che-files-search-max-entries)
                     (maxBytes . ,che-files-search-max-bytes)
                     (maxMatches . ,che-files-search-max-matches)
                     (ignored . ,(vconcat che-files-search-ignored-directory-names))
                     (denied . ,(vconcat che-files-deny-patterns))))))
            (unless (and (file-directory-p directory)
                         (<= 2 (length arguments) 4)
                         (stringp (cadr arguments)) (<= (length (cadr arguments)) 1024)
                         (or (null (nth 2 arguments))
                             (and (stringp (nth 2 arguments))
                                  (<= (length (nth 2 arguments)) 1024))))
              (error "Invalid recursive search arguments"))
            (setq arguments (cons directory (cdr arguments)))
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
                                       (lambda () (finish nil "Recursive search timed out; narrow its scope"))))))
        (error (finish nil (error-message-string err))))
      (list :cancel (lambda () (unless done (setq done t) (retire)))
            :process process))))

(provide 'che-file-search)
