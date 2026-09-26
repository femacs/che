#!/usr/bin/env emacs -Q -batch -l
;;; run-runtime-reliability.el --- Measure Goal and Plan reliability -*- lexical-binding: t; -*-

;;; Commentary:

;; Run from the repository root:
;;   emacs -Q -batch -l tests/performance/run-runtime-reliability.el
;;
;; Set CHAT_RELIABILITY_OUTPUT to persist the JSON record.  The runner executes
;; the directed scenarios before deriving any acceptance value; missing or
;; failing scenarios therefore cannot turn into default passing measurements.

;;; Code:

(require 'ert)
(require 'json)
(require 'seq)
(require 'subr-x)

(defconst che-runtime-reliability--root
  (file-name-as-directory
   (file-truename
    (expand-file-name "../.." (file-name-directory load-file-name)))))
(defconst che-runtime-reliability--state
  (make-temp-file "che-runtime-reliability-" t))

(setq default-directory che-runtime-reliability--root
      che-session-directory
      (expand-file-name "sessions/" che-runtime-reliability--state)
      che-tool-forge-directory
      (expand-file-name "tools/" che-runtime-reliability--state)
      che-edit-backup-directory
      (expand-file-name "backups/" che-runtime-reliability--state)
      che-code-intel-index-directory
      (expand-file-name "index/" che-runtime-reliability--state)
      che-log-file (expand-file-name "chat.log" che-runtime-reliability--state)
(setenv "HOME" che-runtime-reliability--state)
(dolist (directory (list che-session-directory che-tool-forge-directory
                         che-edit-backup-directory
                         che-code-intel-index-directory))
  (make-directory directory t))
(add-to-list 'load-path (expand-file-name "tests/unit" default-directory))
(load (expand-file-name "tests/test-paths.el" default-directory) nil t)
(load (expand-file-name "tests/unit/test-helper.el" default-directory) nil t)
(load (expand-file-name "che.el" default-directory) nil t)
(dolist (file '("test-che-goal.el" "test-che-plan-mode.el"
                "test-che-capability-packs.el"))
  (load (expand-file-name file (expand-file-name "tests/unit" default-directory))
        nil t))

(defconst che-runtime-reliability--groups
  che-coding-acceptance-reliability-scenarios
  "Directed scenarios that produce each non-token reliability value.")

(defun che-runtime-reliability--run-test (name)
  "Run ERT test NAME and return a bounded result alist."
  (ert-run-tests-batch name)
  (let* ((test (ert-get-test name))
         (result (ert-test-most-recent-result test))
         (passed (and result (ert-test-passed-p result))))
    `((test . ,(symbol-name name))
      (passed . ,(if passed t :json-false)))))

(defun che-runtime-reliability--rate (results)
  "Return the passing ratio in RESULTS."
  (let ((passed (seq-count (lambda (result) (eq t (alist-get 'passed result)))
                           results)))
    (/ (float passed) (max 1 (length results)))))

(defun che-runtime-reliability--failure-count (results)
  "Return the number of failed RESULTS."
  (seq-count (lambda (result) (not (eq t (alist-get 'passed result))))
             results))

(defun che-runtime-reliability--median (values)
  "Return the numeric median of VALUES."
  (let* ((sorted (sort (copy-sequence values) #'<))
         (count (length sorted))
         (middle (/ count 2)))
    (if (cl-oddp count)
        (nth middle sorted)
      (/ (+ (nth (1- middle) sorted) (nth middle sorted)) 2.0))))

(defun che-runtime-reliability--projection-samples ()
  "Measure Goal projection share across 20 growing request contexts."
  (che-test-with-temp-dir
   (let* ((session (che-goal-test--session))
          (_goal (che-goal-test--create session))
          (fragment (che-goal-context-fragment session))
          (goal-tokens
           (che-context-count-tokens
            (che-context-fragment-payload fragment)))
          (system-tokens
           (che-context-count-tokens
            (che-tool-caller-build-system-prompt
             (che-code--compose-system-prompt))))
          (schema-tokens
           (che-context-count-tokens
            (json-encode (che-tool-caller-provider-tools))))
          samples)
     (dotimes (index 20)
       (che-session-add-message
        session
        (make-che-message
         :id (format "reliability-user-%d" index) :role :user
         :content (format "turn %d %s" index (make-string 240 ?u))))
       (che-session-add-message
        session
        (make-che-message
         :id (format "reliability-assistant-%d" index) :role :assistant
         :content (format "result %d %s" index (make-string 240 ?a))))
       (let* ((message-tokens
               (che-context-total-tokens (che-session-messages session)))
              (input-tokens
               (+ system-tokens schema-tokens goal-tokens message-tokens))
              (ratio (/ (float goal-tokens) input-tokens)))
         (push `((turn . ,(1+ index))
                 (goalTokens . ,goal-tokens)
                 (inputTokens . ,input-tokens)
                 (ratio . ,ratio))
               samples)))
     (nreverse samples))))

(defun che-runtime-reliability--revision ()
  "Return the exact measured Git revision."
  (string-trim
   (with-temp-buffer
     (unless (zerop (process-file "git" nil t nil "rev-parse" "HEAD"))
       (error "Cannot resolve implementation revision"))
     (buffer-string))))

(defun che-runtime-reliability--tree-clean-p ()
  "Return non-nil when the measured Git worktree has no local changes."
  (string-empty-p
   (with-temp-buffer
     (unless (zerop (process-file "git" nil t nil "status" "--porcelain"))
       (error "Cannot inspect implementation worktree"))
     (string-trim (buffer-string)))))

(defun che-runtime-reliability--gate-record (gate)
  "Return the bounded JSON representation of acceptance GATE."
  `((name . ,(che-coding-acceptance-gate-name gate))
    (status . ,(symbol-name (che-coding-acceptance-gate-status gate)))
    (expected . ,(che-coding-acceptance-gate-expected gate))
    (actual . ,(che-coding-acceptance-gate-actual gate))))

(unwind-protect
    (let (facts evidence all-passed)
      (setq all-passed t)
      (dolist (group che-runtime-reliability--groups)
        (let* ((field (car group))
               (results (mapcar #'che-runtime-reliability--run-test
                                (cdr group)))
               (count-field (string-suffix-p "Count" (symbol-name field)))
               (value (if count-field
                          (che-runtime-reliability--failure-count results)
                        (che-runtime-reliability--rate results))))
          (unless (cl-every (lambda (result) (eq t (alist-get 'passed result)))
                            results)
            (setq all-passed nil))
          (push (cons field value) facts)
          (push (cons field (vconcat results)) evidence)))
      (let* ((projection-results
              (list
               (che-runtime-reliability--run-test
                che-coding-acceptance-reliability-projection-scenario)))
             (samples (che-runtime-reliability--projection-samples))
             (median
              (che-runtime-reliability--median
               (mapcar (lambda (sample) (alist-get 'ratio sample)) samples))))
        (unless (eq t (alist-get 'passed (car projection-results)))
          (setq all-passed nil))
        (push (cons 'goalProjectionMedianRatio median) facts)
        (push (cons 'goalProjectionMedianRatio
                    `((tests . ,(vconcat projection-results))
                      (samples . ,(vconcat samples))))
              evidence))
      (let* ((runtime-reliability (nreverse facts))
             (tree-clean (che-runtime-reliability--tree-clean-p))
             (gates
              (che-coding-acceptance-reliability-gates
               `((runtimeReliability . ,runtime-reliability))))
             (gates-pass
              (cl-every
               (lambda (gate)
                 (eq 'passed (che-coding-acceptance-gate-status gate)))
               gates))
             (allow-dirty
              (equal "1" (getenv "CHAT_RELIABILITY_ALLOW_DIRTY")))
             (record
              `((schemaVersion . 1)
                (implementationRevision . ,(che-runtime-reliability--revision))
                (implementationTreeClean . ,(if tree-clean t :json-false))
                (measuredAt . ,(format-time-string "%FT%T%z"))
                (runtimeReliability . ,runtime-reliability)
                (acceptanceGates . ,(vconcat
                                     (mapcar
                                      #'che-runtime-reliability--gate-record
                                      gates)))
                (evidence . ,(nreverse evidence))))
             (json-encoding-pretty-print t)
             (encoded (json-encode record))
             (output (getenv "CHAT_RELIABILITY_OUTPUT")))
        (unless (and gates-pass (or tree-clean allow-dirty))
          (setq all-passed nil))
        (when output
          (make-directory (file-name-directory (expand-file-name output)) t)
          (with-temp-file output
            (insert encoded "\n")))
        (princ encoded)
        (princ "\n")
        (unless all-passed
          (kill-emacs 1))))
  (when (file-directory-p che-runtime-reliability--state)
    (delete-directory che-runtime-reliability--state t)))

;;; run-runtime-reliability.el ends here
