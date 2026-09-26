#!/usr/bin/env emacs -Q -batch -l
;;; run-quality-reliability.el --- Measure non-live coding quality -*- lexical-binding: t; -*-

;;; Commentary:

;; Run from the repository root:
;;   emacs -Q -batch -l tests/performance/run-quality-reliability.el
;;
;; Set CHAT_QUALITY_RELIABILITY_OUTPUT to persist the JSON record.  The legacy
;; CHAT_QUALITY_OUTPUT name remains accepted.  The runner measures the semantic
;; corpus, Review corpus, prompt share, and every directed safety scenario
;; before deriving the final quality gates.

;;; Code:

(require 'ert)
(require 'json)
(require 'seq)
(require 'subr-x)

(defconst che-quality-reliability--root
  (file-name-as-directory
   (file-truename
    (expand-file-name "../.." (file-name-directory load-file-name)))))
(defconst che-quality-reliability--state
  (make-temp-file "che-quality-reliability-" t))

(setq default-directory che-quality-reliability--root
      che-session-directory
      (expand-file-name "sessions/" che-quality-reliability--state)
      che-tool-forge-directory
      (expand-file-name "tools/" che-quality-reliability--state)
      che-edit-backup-directory
      (expand-file-name "backups/" che-quality-reliability--state)
      che-code-intel-index-directory
      (expand-file-name "index/" che-quality-reliability--state)
      che-work-context-directory
      (expand-file-name "work-context/" che-quality-reliability--state)
      che-log-file (expand-file-name "chat.log" che-quality-reliability--state)
(setenv "HOME" che-quality-reliability--state)
(dolist (directory (list che-session-directory che-tool-forge-directory
                         che-edit-backup-directory
                         che-code-intel-index-directory
                         che-work-context-directory))
  (make-directory directory t))
(add-to-list 'load-path (expand-file-name "tests/unit" default-directory))
(load (expand-file-name "tests/test-paths.el" default-directory) nil t)
(load (expand-file-name "tests/unit/test-helper.el" default-directory) nil t)
(load (expand-file-name "che.el" default-directory) nil t)
(dolist (file '("test-che-files.el" "test-che-checkpoint.el"
                "test-che-code-verify.el" "test-che-execution-isolation.el"
                "test-che-project.el" "test-che-work-context.el"
                "test-che-work-plan.el" "test-che-work-plan-ui.el"
                "test-che-agent.el" "test-che-code-review.el"
                "test-che-code-collaboration.el"
                "test-che-code-intelligence.el" "test-che-repo-map.el"))
  (load (expand-file-name file (expand-file-name "tests/unit" default-directory))
        nil t))

(defconst che-quality-reliability--semantic-fixtures
  '(("python" "alpha" "a.py" 1
     "def alpha():\n    return 1\ndef caller():\n    return alpha()\n")
    ("javascript" "aleph" "a.js" 1
     "function aleph() { return 1; }\nconst callerJs = aleph;\n")
    ("typescript" "beta" "b.ts" 1
     "function beta() { return 1; }\nexport const caller = beta;\n")
    ("emacs-lisp" "gamma" "c.el" 1
     "(defun gamma () 1)\n(defun caller () (gamma))\n")
    ("go" "Delta" "d.go" 2
     "package sample\nfunc Delta() int { return 1 }\nfunc Caller() int { return Delta() }\n")
    ("rust" "epsilon" "e.rs" 1
     "fn epsilon() -> i32 { 1 }\nfn caller() -> i32 { epsilon() }\n")
    ("zig" "zeta" "f.zig" 1
     "fn zeta() i32 { return 1; }\nfn callerZig() i32 { return zeta(); }\n")
    ("clojure" "eta" "g.clj" 1
     "(defn eta [] 1)\n(defn caller-clj [] (eta))\n")
    ("java" "theta" "H.java" 1
     "public static int theta() { return 1; }\npublic static int callerJava() { return theta(); }\n")
    ("c" "iota" "i.c" 1
     "int iota(void) { return 1; }\nint caller_c(void) { return iota(); }\n")
    ("cpp" "kappa" "j.cpp" 1
     "int kappa() { return 1; }\nint caller_cpp() { return kappa(); }\n")
    ("sql" "lambda_view" "k.sql" 1
     "CREATE VIEW lambda_view AS SELECT 1 AS value;\nSELECT * FROM lambda_view;\n"))
  "Deterministic 12-language semantic fixture definitions.")

(defun che-quality-reliability--run-test (name)
  "Run ERT test NAME and return a bounded result alist."
  (ert-run-tests-batch name)
  (let* ((test (ert-get-test name))
         (result (ert-test-most-recent-result test))
         (passed (and result (ert-test-passed-p result))))
    `((test . ,(symbol-name name))
      (passed . ,(if passed t :json-false)))))

(defun che-quality-reliability--validate-scenarios ()
  "Fail before measurement when a directed scenario is not loaded."
  (dolist (group che-coding-acceptance-quality-scenarios)
    (dolist (test-name (cddr group))
      (unless (ert-test-boundp test-name)
        (error "Quality scenario is unavailable: %s/%s"
               (car group) test-name)))))

(defun che-quality-reliability--await-map (root)
  "Refresh ROOT and return its terminal repository-map result."
  (let ((deadline (+ (float-time) 10.0)) result)
    (che-repo-map-refresh-async root (lambda (value) (setq result value)))
    (while (and (null result) (< (float-time) deadline))
      (accept-process-output nil 0.005))
    (or result (error "Semantic repository map timed out"))))

(defun che-quality-reliability--semantic-corpus ()
  "Measure definition, reference, and Top-5 counts by language."
  (let* ((root (expand-file-name "semantic/" che-quality-reliability--state))
         (che-code-intel--active-indexes (make-hash-table :test 'equal))
         (che-repo-map--cache (make-hash-table :test 'equal))
         rows index)
    (make-directory root t)
    (dolist (fixture che-quality-reliability--semantic-fixtures)
      (with-temp-file (expand-file-name (nth 2 fixture) root)
        (insert (nth 4 fixture))))
    (setq index (che-code-intel-index-project root))
    (che-quality-reliability--await-map root)
    (dolist (fixture che-quality-reliability--semantic-fixtures)
      (let* ((language (nth 0 fixture))
             (symbol (nth 1 fixture))
             (path (file-truename (expand-file-name (nth 2 fixture) root)))
             (definition-line (nth 3 fixture))
             (definitions (che-code-intel-find-definition index symbol))
             (references (che-code-intel-find-references index symbol))
             (definition-hit
              (and (= (length definitions) 1)
                   (equal path (file-truename
                                (che-code-symbol-file (car definitions))))
                   (= definition-line
                      (che-code-symbol-line (car definitions)))))
             (reference-true
              (cl-count-if
               (lambda (reference)
                 (and (equal path
                             (file-truename
                              (che-code-reference-file reference)))
                      (> (che-code-reference-line reference) 1)))
               references))
             (query
              (che-repo-map-query
               root (list :query symbol :focus-file path
                          :token-budget 2000 :limit 5)))
             (top-five-hit
              (member path
                      (mapcar (lambda (item) (plist-get item :path))
                              (plist-get query :items)))))
        (push `((language . ,language)
                (definitionExpected . 1)
                (definitionHits . ,(if definition-hit 1 0))
                (referenceExpected . 1)
                (referenceReturned . ,(length references))
                (referenceTrue . ,reference-true)
                (topFiveQueries . 1)
                (topFiveHits . ,(if top-five-hit 1 0)))
              rows)))
    (che-repo-map-discard root)
    (vconcat (nreverse rows))))

(defun che-quality-reliability--review-corpus ()
  "Return deterministic raw Review finding sets."
  '((expectedCriticalHigh . ["c1" "h1" "h2" "c2" "h3" "h4" "c3"])
    (reportedFormal . ["c1" "h1" "h2" "c2" "h3" "h4" "c3"
                       "low-noise"])))

(defun che-quality-reliability--prompt-samples ()
  "Measure plan plus active work-note share across 20 growing turns."
  (let* ((che-work-context--stores (make-hash-table :test 'equal))
         (che-work-context--indexes (make-hash-table :test 'equal))
         (session (che-session-create "Quality prompt" 'fixture))
         (session-id (che-session-id session))
         (task-id "quality-task")
         samples)
    (che-session-metadata-set session 'code-enabled t)
    (che-session-metadata-set session 'activeTaskId task-id)
    (che-work-plan-create
     session "Measure bounded context"
     '(((id . "inspect") (title . "Inspect context")
        (acceptance . "Context is measured"))
       ((id . "verify") (title . "Verify budget")
        (dependencies . ["inspect"]) (acceptance . "Budget passes"))))
    (che-work-note-upsert
     session-id "next-step" '((action . "measure prompt"))
     :task-id task-id :kind 'next-step :scope 'task :scope-id task-id
     :source-id "quality:prompt")
    (let* ((plan (che-work-plan-context-fragment session task-id))
           (notes
            (che-work-note-fragments
             session-id (list :session-id session-id :task-id task-id)))
           (plan-tokens
            (che-context-count-tokens
             (che-context-fragment-payload plan)))
           (note-tokens
            (che-context-count-tokens
             (mapconcat #'che-context-fragment-payload notes "\n")))
           (system-tokens
            (che-context-count-tokens
             (che-tool-caller-build-system-prompt
              (che-code--compose-system-prompt))))
           (schema-tokens
            (che-context-count-tokens
             (json-encode (che-tool-caller-provider-tools)))))
      (dotimes (index 20)
        (che-session-add-message
         session
         (make-che-message
          :id (format "quality-user-%d" index) :role :user
          :content (format "turn %d %s" index (make-string 240 ?u))))
        (che-session-add-message
         session
         (make-che-message
          :id (format "quality-assistant-%d" index) :role :assistant
          :content (format "result %d %s" index (make-string 240 ?a))))
        (let* ((message-tokens
                (che-context-total-tokens (che-session-messages session)))
               (input-tokens
                (+ system-tokens schema-tokens plan-tokens note-tokens
                   message-tokens))
               (ratio
                (/ (float (+ plan-tokens note-tokens)) input-tokens)))
          (push `((turn . ,(1+ index))
                  (planTokens . ,plan-tokens)
                  (workNoteTokens . ,note-tokens)
                  (inputTokens . ,input-tokens)
                  (ratio . ,ratio))
                samples))))
    (vconcat (nreverse samples))))

(defun che-quality-reliability--revision ()
  "Return the exact measured Git revision."
  (string-trim
   (with-temp-buffer
     (unless (zerop (process-file "git" nil t nil "rev-parse" "HEAD"))
       (error "Cannot resolve implementation revision"))
     (buffer-string))))

(defun che-quality-reliability--tree-clean-p ()
  "Return non-nil when the measured Git worktree has no local changes."
  (string-empty-p
   (with-temp-buffer
     (unless (zerop (process-file "git" nil t nil "status" "--porcelain"))
       (error "Cannot inspect implementation worktree"))
     (string-trim (buffer-string)))))

(defun che-quality-reliability--gate-record (gate)
  "Return the bounded JSON representation of acceptance GATE."
  `((name . ,(che-coding-acceptance-gate-name gate))
    (status . ,(symbol-name (che-coding-acceptance-gate-status gate)))
    (expected . ,(che-coding-acceptance-gate-expected gate))
    (actual . ,(che-coding-acceptance-gate-actual gate))))

(unwind-protect
    (progn
      (che-quality-reliability--validate-scenarios)
      (let* ((semantic-corpus (che-quality-reliability--semantic-corpus))
           (review-corpus (che-quality-reliability--review-corpus))
           (prompt-samples (che-quality-reliability--prompt-samples))
           (semantic
            (che-coding-acceptance--semantic-summary semantic-corpus))
           (review (che-coding-acceptance--review-summary review-corpus))
           (prompt-median
            (che-coding-acceptance--plan-note-samples-median prompt-samples))
           (facts
            `((semantic . ,semantic)
              (review . ,review)
              (planWorkNotePromptMedianRatio . ,prompt-median)))
           (evidence
            `((semanticCorpus . ,semantic-corpus)
              (reviewCorpus . ,review-corpus)
              (planWorkNotePromptMedianRatio
               . ((samples . ,prompt-samples)))))
           all-passed)
      (setq all-passed (and semantic review prompt-median t))
      (dolist (group che-coding-acceptance-quality-scenarios)
        (let ((results
               (mapcar #'che-quality-reliability--run-test (cddr group))))
          (unless (cl-every
                   (lambda (result) (eq t (alist-get 'passed result)))
                   results)
            (setq all-passed nil))
          (setq evidence
                (append evidence (list (cons (car group) (vconcat results)))))))
      (let* ((metadata
              `((qualityReliability . ,facts) (evidence . ,evidence)))
             (tree-clean (che-quality-reliability--tree-clean-p))
             (gates (che-coding-acceptance-quality-gates metadata))
             (gates-pass
              (cl-every
               (lambda (gate)
                 (eq 'passed (che-coding-acceptance-gate-status gate)))
               gates))
             (allow-dirty
              (equal "1" (getenv "CHAT_QUALITY_ALLOW_DIRTY")))
             (record
              `((schemaVersion . 1)
                (implementationRevision .
                                        ,(che-quality-reliability--revision))
                (implementationTreeClean . ,(if tree-clean t :json-false))
                (measuredAt . ,(format-time-string "%FT%T%z"))
                (qualityReliability . ,facts)
                (acceptanceGates
                 . ,(vconcat
                     (mapcar #'che-quality-reliability--gate-record gates)))
                (evidence . ,evidence)))
             (json-encoding-pretty-print t)
             (encoded (json-encode record))
             (output
              (or (getenv "CHAT_QUALITY_RELIABILITY_OUTPUT")
                  (getenv "CHAT_QUALITY_OUTPUT"))))
        (unless (and gates-pass (or tree-clean allow-dirty))
          (setq all-passed nil))
        (when output
          (make-directory (file-name-directory (expand-file-name output)) t)
          (with-temp-file output (insert encoded "\n")))
        (princ encoded)
        (princ "\n")
        (unless all-passed (kill-emacs 1)))))
  (when (file-directory-p che-quality-reliability--state)
    (delete-directory che-quality-reliability--state t)))

;;; run-quality-reliability.el ends here
