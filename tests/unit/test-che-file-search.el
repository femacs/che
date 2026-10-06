;;; test-che-file-search.el --- Recursive search isolation -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-files)
(require 'che-file-search)

(ert-deftest che-file-search-caps-traversal-and-matches ()
  (che-test-with-temp-dir
   (let ((che-files-allowed-directories (list temp-dir))
         (che-files-search-max-entries 3)
         (che-files-search-max-matches 2))
     (dotimes (i 12)
       (with-temp-file (expand-file-name (format "source-%d.txt" i) temp-dir)
         (insert "needle")))
     (let ((result (che-files-find temp-dir "needle")))
       (should (<= (plist-get result :visited-entries) 3))
       (should (= (plist-get result :match-count) 2))
       (should (plist-get result :truncated))
       (should (equal "match-limit" (plist-get result :limit-reason))))
     (let ((result (che-files-find temp-dir "absent")))
       (should (= (plist-get result :visited-entries) 3))
       (should (equal "entry-limit" (plist-get result :limit-reason)))))))

(ert-deftest che-file-search-byte-limit-and-growth-stay-bounded ()
  (che-test-with-temp-dir
   (let ((che-files-allowed-directories (list temp-dir))
         (che-files-search-max-bytes 5)
         (che-files-max-size 10))
     (with-temp-file (expand-file-name "source.txt" temp-dir) (insert "needle"))
     (let ((result (che-files-find temp-dir "needle")))
       (should (equal "byte-limit" (plist-get result :limit-reason)))
       (should (<= (plist-get result :scanned-bytes) 5))
       (should-not (plist-get result :matches)))
     (let ((check (symbol-function 'che-files--check-size))
           (read-file (symbol-function 'insert-file-contents-literally))
           read-bound)
       (cl-letf (((symbol-function 'che-files--check-size)
                  (lambda (file)
                    (funcall check file)
                    (with-temp-file file (insert (make-string 100 ?x)))))
                 ((symbol-function 'insert-file-contents-literally)
                  (lambda (file &optional visit begin end replace)
                    (setq read-bound end)
                    (funcall read-file file visit begin end replace))))
         (let ((result (che-files-find temp-dir "needle")))
           (should (equal "byte-limit" (plist-get result :limit-reason)))
           (should (= 6 read-bound))
           (should (= 0 (plist-get result :scanned-bytes)))))))))

(ert-deftest che-file-search-does-not-follow-symlinks-or-read-denied-leaves ()
  (che-test-with-temp-dir
   (let ((che-files-allowed-directories (list temp-dir)))
     (with-temp-file (expand-file-name ".env" temp-dir) (insert "needle"))
     (with-temp-file (expand-file-name "source.txt" temp-dir) (insert "needle"))
     (make-symbolic-link temp-dir (expand-file-name "cycle" temp-dir))
     (let ((result (che-files-find temp-dir "needle")))
       (should (= (plist-get result :match-count) 1))
       (should (= (plist-get result :skipped-files) 2))))))

(ert-deftest che-file-search-native-worker-leaves-parent-responsive ()
  (che-test-with-temp-dir
   (let ((che-files-allowed-directories (list temp-dir))
         (che-files-search-max-matches 2)
         result failure handle tick-timer (ticks 0) (returned-at 0))
     (dotimes (i 30)
       (with-temp-file (expand-file-name (format "source-%d.txt" i) temp-dir)
         (insert "needle")))
     (unwind-protect
         (progn
           (setq tick-timer (run-at-time 0 0.01 (lambda () (cl-incf ticks))))
           (let ((before (float-time)))
             (setq handle (che-file-search-async
                           (list temp-dir "needle")
                           (lambda (value) (setq result value))
                           (lambda (value) (setq failure value))))
             (setq returned-at (- (float-time) before)))
           (should (processp (plist-get handle :process)))
           (let ((deadline (+ (float-time) 5)))
             (while (and (not result) (not failure) (< (float-time) deadline))
               (accept-process-output nil 0.01)))
           (should-not failure)
           (should result)
           (should (< returned-at 0.5))
           (should (> ticks 0))
           (should (= 2 (plist-get result :match-count)))
           (should (plist-get result :truncated))
           (should-not (process-live-p (plist-get handle :process))))
       (when (timerp tick-timer) (cancel-timer tick-timer))
       (when handle (funcall (plist-get handle :cancel)))))))

(ert-deftest che-file-search-cancel-and-timeout-settle-once ()
  (che-test-with-temp-dir
   (let* ((che-files-allowed-directories (list temp-dir))
          (worker (expand-file-name "slow-worker.el" temp-dir))
          (che-file-search-worker-file worker)
          (che-file-search-timeout 0.05)
          (successes 0) (failures 0) handle)
     (with-temp-file worker
       (insert ";;; slow-worker.el -*- lexical-binding: t; -*-\n(sleep-for 2)\n(kill-emacs 0)\n"))
     (unwind-protect
         (progn
           (setq handle (che-file-search-async
                         (list temp-dir "needle")
                         (lambda (_) (cl-incf successes))
                         (lambda (_) (cl-incf failures))))
           (let ((deadline (+ (float-time) 2)))
             (while (and (= failures 0) (< (float-time) deadline))
               (accept-process-output nil 0.01)))
           (should (= failures 1))
           (should (= successes 0))
           (should-not (process-live-p (plist-get handle :process)))
           (funcall (plist-get handle :cancel))
           (should (= failures 1))
           (setq handle (che-file-search-async
                         (list temp-dir "needle")
                         (lambda (_) (cl-incf successes))
                         (lambda (_) (cl-incf failures))))
           (funcall (plist-get handle :cancel))
           (accept-process-output nil 0.1)
           (should (= failures 1))
           (should (= successes 0))
           (should-not (process-live-p (plist-get handle :process))))
       (when handle (funcall (plist-get handle :cancel)))))))

(ert-deftest che-file-search-tool-uses-the-owned-async-runner ()
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-files-register-built-in-tools)
    (should (eq #'che-file-search-async
                (che-forged-tool-async-function (che-tool-forge-get 'files_find))))))


(ert-deftest che-file-grep-native-worker-isolated-and-case-preserving ()
  (che-test-with-temp-dir
   (let* ((che-files-allowed-directories (list temp-dir))
          (case-fold-search nil)
          (file (expand-file-name "grep.txt" temp-dir))
          (pattern (copy-sequence "needle"))
          result failure handle timer (ticks 0))
     (with-temp-file file (insert "before\nNeedle\nneedle\nafter\n"))
     (unwind-protect
         (progn
           (setq timer (run-at-time 0 0.01 (lambda () (cl-incf ticks))))
           ;; The parent must never perform the scan, even for small files.
           (cl-letf (((symbol-function 'che-files-grep)
                      (lambda (&rest _) (ert-fail "Parent performed grep"))))
             (setq handle (che-file-grep-async
                           (list pattern file 1)
                           (lambda (value) (setq result value))
                           (lambda (value) (setq failure value)))))
           (aset pattern 0 ?N)
           (should (processp (plist-get handle :process)))
           (let ((deadline (+ (float-time) 5)))
             (while (and (not result) (not failure) (< (float-time) deadline))
               (accept-process-output nil 0.01)))
           (should-not failure)
           (should result)
           (should (equal "needle" (plist-get result :pattern)))
           (should (> ticks 0))
           (should (= 1 (plist-get result :match-count)))
           (should (= 3 (plist-get (car (plist-get result :matches)) :line-num)))
           (should (equal "Needle\n"
                          (plist-get (car (plist-get result :matches)) :context-before)))
           (should-not (process-live-p (plist-get handle :process))))
       (when (timerp timer) (cancel-timer timer))
       (when handle (funcall (plist-get handle :cancel)))))))

(ert-deftest che-file-grep-output-budget-limits-repeated-context ()
  (che-test-with-temp-dir
   (let* ((che-files-allowed-directories (list temp-dir))
          (file (expand-file-name "dense.txt" temp-dir)))
     (with-temp-file file
       (dotimes (_ 200) (insert "needle" (make-string 400 ?x) "\n")))
     (let ((result (che-files-grep "needle" file 20)))
       (should (plist-get result :truncated))
       (should (equal "output-limit" (plist-get result :limit-reason)))
       (should (> (plist-get result :match-count) 0))
       (should (< (plist-get result :match-count) 200))
       (should (<= (plist-get result :result-bytes) 65536))))))

(ert-deftest che-file-grep-growth-after-stat-has-bounded-read ()
  (che-test-with-temp-dir
   (let* ((che-files-allowed-directories (list temp-dir))
          (che-files-max-size 32)
          (file (expand-file-name "growing.txt" temp-dir))
          (check (symbol-function 'che-files--check-size))
          (read-file (symbol-function 'insert-file-contents))
          read-end)
     (with-temp-file file (insert "needle"))
     (cl-letf (((symbol-function 'che-files--check-size)
                (lambda (path)
                  (funcall check path)
                  (with-temp-file path (insert (make-string 2048 ?x)))))
               ((symbol-function 'insert-file-contents)
                (lambda (path &optional visit begin end replace)
                  (setq read-end end)
                  (funcall read-file path visit begin end replace))))
       (should-error (che-files-grep "needle" file))
       (should (= 33 read-end))))))

(ert-deftest che-file-grep-timeout-and-cancel-do-not-repeat-callback ()
  (che-test-with-temp-dir
   (let* ((che-files-allowed-directories (list temp-dir))
          (file (expand-file-name "input.txt" temp-dir))
          (worker (expand-file-name "slow.el" temp-dir))
          (che-file-search-worker-file worker)
          (che-file-search-timeout 0.05)
          (successes 0) (failures 0) handle)
     (with-temp-file file (insert "needle"))
     (with-temp-file worker
       (insert ";;; slow.el -*- lexical-binding: t; -*-\n(sleep-for 2)\n(kill-emacs 0)\n"))
     (unwind-protect
         (progn
           (setq handle (che-file-grep-async
                         (list "needle" file)
                         (lambda (_) (cl-incf successes))
                         (lambda (_) (cl-incf failures))))
           (let ((deadline (+ (float-time) 2)))
             (while (and (= failures 0) (< (float-time) deadline))
               (accept-process-output nil 0.01)))
           (should (= failures 1))
           (should (= successes 0))
           (should-not (process-live-p (plist-get handle :process)))
           (funcall (plist-get handle :cancel))
           (setq handle (che-file-grep-async
                         (list "needle" file)
                         (lambda (_) (cl-incf successes))
                         (lambda (_) (cl-incf failures))))
           (funcall (plist-get handle :cancel))
           (accept-process-output nil 0.1)
           (should (= failures 1))
           (should (= successes 0))
           (should-not (process-live-p (plist-get handle :process))))
       (when handle (funcall (plist-get handle :cancel)))))))

(ert-deftest che-file-grep-tool-uses-owned-async-runner ()
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-files-register-built-in-tools)
    (should (eq #'che-file-grep-async
                (che-forged-tool-async-function (che-tool-forge-get 'files_grep))))))


(ert-deftest che-file-grep-does-not-expand-file-handlers ()
  (che-test-with-temp-dir
   (let* ((che-files-allowed-directories (list temp-dir))
          (file (expand-file-name "packed.txt" temp-dir))
          (expansions 0))
     (with-temp-file file (insert "needle\n"))
     (let ((file-name-handler-alist
            (list
             (cons (regexp-quote file)
                   (lambda (operation &rest args)
                     (if (eq operation 'insert-file-contents)
                         (progn (cl-incf expansions)
                                (error "Unbounded handler expansion"))
                       (let ((file-name-handler-alist nil))
                         (apply operation args))))))))
       (should (= 1 (plist-get (che-files-grep "needle" file) :match-count)))
       (should (= 0 expansions))))))

(ert-deftest che-file-grep-native-worker-invalid-regexp-fails-once ()
  (che-test-with-temp-dir
   (let* ((che-files-allowed-directories (list temp-dir))
          (file (expand-file-name "invalid.txt" temp-dir))
          handle failure (successes 0) (failures 0))
     (with-temp-file file (insert "needle\n"))
     (unwind-protect
         (progn
           (setq handle (che-file-grep-async
                         (list "[" file)
                         (lambda (_) (cl-incf successes))
                         (lambda (value) (setq failure value) (cl-incf failures))))
           (let ((deadline (+ (float-time) 5)))
             (while (and (= failures 0) (< (float-time) deadline))
               (accept-process-output nil 0.01)))
           (should failure)
           (should (= failures 1))
           (should (= successes 0))
           (should-not (process-live-p (plist-get handle :process)))
           (funcall (plist-get handle :cancel))
           (accept-process-output nil 0.05)
           (should (= failures 1)))
       (when handle (funcall (plist-get handle :cancel)))))))

(provide 'test-che-file-search)

(ert-deftest che-file-search-native-zero-match-explains-literal-pipe ()
  (che-test-with-temp-dir
   (let* ((path (expand-file-name "source.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file path (insert "alpha\nbeta\n"))
     (dolist (operation '(find grep))
       (dolist (pattern '("alpha|beta" "alpha\\|beta"))
         (let (result failure handle)
           (unwind-protect
               (progn
                 (setq handle (che-file-search-async
                               (list (if (eq operation 'grep) path temp-dir) pattern nil)
                               (lambda (value) (setq result value))
                               (lambda (value) (setq failure value)) operation))
                 (let ((deadline (+ (float-time) 5)))
                   (while (and (not result) (not failure) (< (float-time) deadline))
                     (accept-process-output nil 0.01)))
                 (should-not failure)
                 (should (equal (plist-get result :pattern) pattern))
                 (should (equal (plist-get result :pattern-syntax) "emacs"))
                 (if (equal pattern "alpha|beta")
                     (progn (should (= (plist-get result :match-count) 0))
                            (should (string-match-p "literal" (plist-get result :pattern-note))))
                   (should (> (plist-get result :match-count) 0))
                   (should-not (plist-get result :pattern-note))))
             (when handle (funcall (plist-get handle :cancel)))))))
     (should-not (che-file-search--literal-pipe-p "alpha\\|beta"))
     (should (che-file-search--literal-pipe-p "alpha\\\\|beta"))
     (let ((result (che-file-search--annotate-pattern
                    '(:pattern "alpha|beta" :matches ("literal hit")))))
       (should-not (plist-get result :pattern-note))))))

(ert-deftest che-file-search-native-worker-accepts-unicode-request ()
  "Native request transport preserves non-ASCII paths and search patterns."
  (che-test-with-temp-dir
   (let* ((directory (expand-file-name "资料" temp-dir))
          (path (expand-file-name "任务.txt" directory))
          (che-files-allowed-directories (list temp-dir)))
     (make-directory directory)
     (let ((coding-system-for-write 'utf-8-unix))
       (with-temp-file path (insert "需要通知\n")))
     (dolist (operation '(find grep))
       (let (result failure handle)
         (unwind-protect
             (progn
               (setq handle
                     (che-file-search-async
                      (list (if (eq operation 'grep) path directory) "需要通知")
                      (lambda (value) (setq result value))
                      (lambda (value) (setq failure value)) operation))
               (let ((deadline (+ (float-time) 5)))
                 (while (and (not result) (not failure) (< (float-time) deadline))
                   (accept-process-output nil 0.01)))
               (should-not failure)
               (should (= 1 (plist-get result :match-count))))
           (when handle (funcall (plist-get handle :cancel)))))))))
