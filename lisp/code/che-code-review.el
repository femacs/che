;;; che-code-review.el --- Typed independent code review -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Independent review sessions receive bounded repository evidence and a
;; read-only capability profile.  Their output is parsed into strict findings
;; that can be persisted as lifecycle facts and navigated in Emacs.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'che-event)
(require 'che-session)
(require 'che-task)

(defgroup che-code-review nil
  "Independent typed code review."
  :group 'chat)

(defcustom che-code-review-diff-limit 120000
  "Maximum diff characters supplied to one reviewer."
  :type 'integer
  :group 'che-code-review)

(defcustom che-code-review-evidence-limit 24000
  "Maximum repo-map or verification evidence characters per section."
  :type 'integer
  :group 'che-code-review)

(defcustom che-code-review-verify-high-severity t
  "Whether critical and high findings receive an independent verdict."
  :type 'boolean
  :group 'che-code-review)

(define-error 'che-code-review-invalid "Invalid structured review output")

(cl-defstruct (che-code-review-finding
               (:constructor che-code-review-finding-create))
  id severity original-severity path line title evidence recommendation
  status verifier-id)

(cl-defstruct (che-code-review-result
               (:constructor che-code-review-result-create))
  id session-id task-id project-root objective base-revision status findings
  verification-id created-at completed-at error)

(defvar che-code-review--results (make-hash-table :test 'equal)
  "Review results keyed by stable id.")

(defvar che-code-review-start-agent-function #'che-subagent-start-agent
  "Function used to launch isolated review agents.")

(defvar che--current-session)

(defvar-local che-code-review--view-result nil)

(defun che-code-review--now-ms ()
  "Return the current time in milliseconds."
  (floor (* 1000 (float-time))))

(defun che-code-review--new-id (prefix)
  "Return a fresh identifier with PREFIX."
  (che-session-new-message-id prefix))

(defun che-code-review--bounded (value limit)
  "Return VALUE bounded to LIMIT characters."
  (let ((text (if (stringp value) value (prin1-to-string value))))
    (if (> (length text) limit)
        (concat (substring text 0 limit) "\n[truncated]")
      text)))

(defun che-code-review--git (root &rest arguments)
  "Run read-only Git ARGUMENTS in ROOT and return stdout."
  (let ((default-directory (file-name-as-directory (expand-file-name root))))
    (with-temp-buffer
      (let ((exit (apply #'process-file "git" nil t nil arguments)))
        (unless (zerop exit)
          (error "git %s failed: %s"
                 (string-join arguments " ")
                 (string-trim (buffer-string))))
        (string-trim-right (buffer-string))))))

(defun che-code-review-project-root (directory)
  "Return the canonical Git root containing DIRECTORY."
  (file-name-as-directory
   (file-truename
    (che-code-review--git directory "rev-parse" "--show-toplevel"))))

(defun che-code-review-read-diff (project-root &optional base-revision)
  "Return a bounded diff in PROJECT-ROOT from BASE-REVISION."
  (let* ((root (che-code-review-project-root project-root))
         (base (or base-revision "HEAD")))
    (che-code-review--bounded
     (che-code-review--git root "diff" "--binary" base "--")
     che-code-review-diff-limit)))

(defun che-code-review-read-repo-map (project-root query &optional changed)
  "Return bounded ranked repo-map evidence for QUERY and CHANGED files."
  (require 'che-repo-map)
  (che-code-review--bounded
   (che-repo-map-query
    (che-code-review-project-root project-root)
    (list :query query :changed-files changed :limit 20 :token-budget 3000))
   che-code-review-evidence-limit))

(defun che-code-review--field (object name)
  "Read NAME from JSON alist OBJECT."
  (or (alist-get name object)
      (alist-get (symbol-name name) object nil nil #'equal)))

(defun che-code-review--required-text (object field)
  "Return required nonblank FIELD from OBJECT."
  (let ((value (che-code-review--field object field)))
    (unless (and (stringp value) (not (string-blank-p value)))
      (signal 'che-code-review-invalid
              (list (format "missing or blank %s" field))))
    value))

(defun che-code-review--severity (value)
  "Normalize and validate finding severity VALUE."
  (let ((severity (and (stringp value) (intern (downcase value)))))
    (unless (memq severity '(critical high medium low))
      (signal 'che-code-review-invalid
              (list (format "invalid severity: %S" value))))
    severity))

(defun che-code-review--canonical-path (root value)
  "Return canonical relative VALUE beneath ROOT."
  (unless (and (stringp value) (not (string-blank-p value)))
    (signal 'che-code-review-invalid (list "missing path")))
  (let* ((root (file-name-as-directory (file-truename root)))
         (absolute (expand-file-name value root)))
    (unless (file-in-directory-p absolute root)
      (signal 'che-code-review-invalid
              (list (format "finding path escapes project: %s" value))))
    (file-relative-name absolute root)))

(defun che-code-review--json-object (value)
  "Decode VALUE into a JSON object alist."
  (if (stringp value)
      (let* ((start (string-match "{" value))
             (end (and start (cl-position ?} value :from-end t))))
        (unless (and start end)
          (signal 'che-code-review-invalid (list "missing JSON object")))
        (condition-case err
            (json-parse-string
             (substring value start (1+ end))
             :object-type 'alist :array-type 'list
             :null-object nil :false-object nil)
          (error
           (signal 'che-code-review-invalid
                   (list (error-message-string err))))))
    value))

(defun che-code-review-parse (value project-root)
  "Parse strict review VALUE for PROJECT-ROOT into typed findings."
  (let* ((object (che-code-review--json-object value))
         (raw (che-code-review--field object 'findings))
         (seen (make-hash-table :test 'equal))
         findings)
    (unless (listp raw)
      (signal 'che-code-review-invalid (list "findings must be an array")))
    (dolist (item raw)
      (let* ((path (che-code-review--canonical-path
                    project-root (che-code-review--field item 'path)))
             (line (che-code-review--field item 'line))
             (title (che-code-review--required-text item 'title))
             (evidence (che-code-review--required-text item 'evidence))
             (severity (che-code-review--severity
                        (che-code-review--field item 'severity)))
             (key (list path line (downcase title))))
        (unless (and (integerp line) (> line 0))
          (signal 'che-code-review-invalid
                  (list (format "invalid line for %s" path))))
        (when (gethash key seen)
          (signal 'che-code-review-invalid
                  (list (format "duplicate finding at %s:%s" path line))))
        (puthash key t seen)
        (push
         (che-code-review-finding-create
          :id (or (che-code-review--field item 'id)
                  (che-code-review--new-id "finding"))
          :severity severity :original-severity severity
          :path path :line line :title title :evidence evidence
          :recommendation (che-code-review--field item 'recommendation)
          :status 'open)
         findings)))
    (nreverse findings)))

(defun che-code-review-apply-verdict (finding value)
  "Apply a constrained verifier VALUE to FINDING.

The verifier may confirm, downgrade, or reject.  It cannot change the path,
line, title, evidence, or original severity."
  (let* ((object (che-code-review--json-object value))
         (id (che-code-review--required-text object 'finding_id))
         (decision-text (che-code-review--required-text object 'decision))
         (decision (intern (downcase decision-text)))
         (severity-value (che-code-review--field object 'severity))
         (rank '((critical . 4) (high . 3) (medium . 2) (low . 1))))
    (unless (equal id (che-code-review-finding-id finding))
      (signal 'che-code-review-invalid (list "verifier finding_id mismatch")))
    (unless (memq decision '(confirm downgrade reject))
      (signal 'che-code-review-invalid (list "invalid verifier decision")))
    (pcase decision
      ('confirm (setf (che-code-review-finding-status finding) 'confirmed))
      ('reject (setf (che-code-review-finding-status finding) 'rejected))
      ('downgrade
       (let ((severity (che-code-review--severity severity-value)))
         (unless (< (alist-get severity rank)
                    (alist-get (che-code-review-finding-original-severity
                                finding) rank))
           (signal 'che-code-review-invalid
                   (list "verifier may only lower severity")))
         (setf (che-code-review-finding-severity finding) severity
               (che-code-review-finding-status finding) 'downgraded))))
    finding))

(defun che-code-review--finding-data (finding)
  "Return durable bounded data for FINDING."
  `((id . ,(che-code-review-finding-id finding))
    (severity . ,(symbol-name (che-code-review-finding-severity finding)))
    (originalSeverity . ,(symbol-name
                          (che-code-review-finding-original-severity finding)))
    (path . ,(che-code-review-finding-path finding))
    (line . ,(che-code-review-finding-line finding))
    (title . ,(che-code-review--bounded
               (che-code-review-finding-title finding) 300))
    (evidence . ,(che-code-review--bounded
                  (che-code-review-finding-evidence finding) 1200))
    (status . ,(symbol-name (che-code-review-finding-status finding)))))

(defun che-code-review-result-data (result)
  "Return the durable public projection for RESULT."
  `((id . ,(che-code-review-result-id result))
    (status . ,(symbol-name (che-code-review-result-status result)))
    (projectRoot . ,(che-code-review-result-project-root result))
    (baseRevision . ,(che-code-review-result-base-revision result))
    (verificationId . ,(che-code-review-result-verification-id result))
    (findings . ,(mapcar #'che-code-review--finding-data
                         (che-code-review-result-findings result)))))

(defun che-code-review--emit (type result &optional finding)
  "Emit bounded review TYPE for RESULT and optional FINDING."
  (che-event-emit
   type :session-id (che-code-review-result-session-id result)
   :task-id (che-code-review-result-task-id result)
   :source 'code-review :subject result
   :payload
   (if finding
       `((review_id . ,(che-code-review-result-id result))
         (finding_id . ,(che-code-review-finding-id finding))
         (severity . ,(symbol-name
                       (che-code-review-finding-severity finding)))
         (path . ,(che-code-review-finding-path finding))
         (line . ,(che-code-review-finding-line finding))
         (title . ,(che-code-review--bounded
                    (che-code-review-finding-title finding) 200))
         (evidence_digest . ,(secure-hash
                              'sha256
                              (che-code-review-finding-evidence finding)))
         (status . ,(symbol-name (che-code-review-finding-status finding))))
     `((review_id . ,(che-code-review-result-id result))
       (status . ,(symbol-name (che-code-review-result-status result)))
       (finding_count . ,(length (che-code-review-result-findings result)))))))

(defun che-code-review-build-prompt
    (objective base-revision diff repo-map verification)
  "Build one bounded independent review prompt from explicit evidence."
  (format
   (concat
    "Review the supplied change independently. You have read-only tools. "
    "Do not edit files or run commands with write effects. Return exactly one "
    "JSON object: {\"findings\":[{\"id\":\"stable-id\","
    "\"severity\":\"critical|high|medium|low\",\"path\":\"relative/path\","
    "\"line\":1,\"title\":\"...\",\"evidence\":\"...\","
    "\"recommendation\":\"...\"}]}. Use an empty array when there are no "
    "actionable defects. Every finding must identify a changed-file line and "
    "concrete evidence.\n\nOBJECTIVE\n%s\n\nBASE REVISION\n%s\n\nDIFF\n%s"
    "\n\nREPO MAP\n%s\n\nVERIFICATION EVIDENCE\n%s")
   (che-code-review--bounded objective 8000)
   base-revision
   (che-code-review--bounded diff che-code-review-diff-limit)
   (che-code-review--bounded repo-map che-code-review-evidence-limit)
   (che-code-review--bounded verification che-code-review-evidence-limit)))

(defun che-code-review--verifier-prompt (finding)
  "Return constrained verifier prompt for FINDING."
  (format
   (concat
    "Independently verify this finding using read-only evidence. Return exactly "
    "{\"finding_id\":\"%s\",\"decision\":\"confirm|downgrade|reject\","
    "\"severity\":\"critical|high|medium|low\"}. Severity is required only "
    "for downgrade. You cannot rewrite the finding.\n\n%s")
   (che-code-review-finding-id finding)
   (json-serialize (che-code-review--finding-data finding))))

(defun che-code-review--finish (result task status &optional error)
  "Finish RESULT and TASK with STATUS and optional ERROR."
  (setf (che-code-review-result-status result) status
        (che-code-review-result-error result) error
        (che-code-review-result-completed-at result) (che-code-review--now-ms))
  (puthash (che-code-review-result-id result) result che-code-review--results)
  (che-task-transition
   task (if (eq status 'completed) 'completed 'failed)
   :result (and (eq status 'completed) (che-code-review-result-data result))
   :error error)
  (che-code-review--emit 'review-completed result)
  result)

(defun che-code-review--verify-findings
    (result task parent findings complete error-callback)
  "Verify FINDINGS sequentially, then COMPLETE RESULT."
  (if-let* ((finding (car findings)))
      (funcall
       che-code-review-start-agent-function
       "Review verifier" (che-code-review--verifier-prompt finding) parent
       (lambda (response)
         (condition-case err
             (progn
               (setf (che-code-review-finding-verifier-id finding)
                     (che-code-review--field response 'id))
               (che-code-review-apply-verdict
                finding (che-code-review--field response 'summary))
               (che-code-review--emit 'review-finding result finding)
               (che-code-review--verify-findings
                result task parent (cdr findings) complete error-callback))
           (error
            (let ((message (error-message-string err)))
              (che-code-review--finish result task 'failed message)
              (funcall error-callback message)))))
       (lambda (message)
         (che-code-review--finish result task 'failed message)
         (funcall error-callback message))
       4 '(:profile review))
    (che-code-review--finish result task 'completed)
    (funcall complete result)))

(cl-defun che-code-review-start
    (parent-session objective &key project-root base-revision diff repo-map
                    verification verification-id
                    (verify-high che-code-review-verify-high-severity)
                    on-complete on-error)
  "Start an independent typed review for OBJECTIVE in PROJECT-ROOT."
  (let* ((root (che-code-review-project-root
                (or project-root
                    (che-session-working-directory parent-session))))
         (base (or base-revision
                   (che-code-review--git root "rev-parse" "HEAD")))
         (diff (or diff (che-code-review-read-diff root base)))
         (repo-map (or repo-map
                       (che-code-review-read-repo-map root objective)))
         (verification (or verification "No verification evidence supplied."))
         (id (che-code-review--new-id "review"))
         (task
          (che-task-adopt
           :id id :kind 'review :title "Independent code review"
           :status 'queued :session-id (che-session-id parent-session)
           :source 'code-review
           :resources (list (list :key (concat "path:" root) :mode 'read))
           :payload `((baseRevision . ,base)
                      (verificationId . ,verification-id))))
         (result
          (che-code-review-result-create
           :id id :session-id (che-session-id parent-session) :task-id id
           :project-root root :objective objective :base-revision base
           :status 'running :verification-id verification-id
           :created-at (che-code-review--now-ms))))
    (puthash id result che-code-review--results)
    (che-task-transition task 'running)
    (che-code-review--emit 'review-started result)
    (funcall
     che-code-review-start-agent-function
     "Read-only code review"
     (che-code-review-build-prompt objective base diff repo-map verification)
     parent-session
     (lambda (response)
       (condition-case err
           (let ((findings
                  (che-code-review-parse
                   (che-code-review--field response 'summary) root)))
             (setf (che-code-review-result-findings result) findings)
             (dolist (finding findings)
               (che-code-review--emit 'review-finding result finding))
             (let ((high
                    (and verify-high
                         (seq-filter
                          (lambda (finding)
                            (memq (che-code-review-finding-severity finding)
                                  '(critical high)))
                          findings))))
               (if high
                   (che-code-review--verify-findings
                    result task parent-session high
                    (or on-complete #'ignore) (or on-error #'ignore))
                 (che-code-review--finish result task 'completed)
                 (when on-complete (funcall on-complete result)))))
         (error
          (let ((message (error-message-string err)))
            (che-code-review--finish result task 'failed message)
            (when on-error (funcall on-error message))))))
     (lambda (message)
       (che-code-review--finish result task 'failed message)
       (when on-error (funcall on-error message)))
     8 '(:profile review))
    result))

(defun che-code-review-get (id)
  "Return review result ID."
  (gethash id che-code-review--results))

(defun che-code-review-list (&optional session-id)
  "Return review results, optionally restricted to SESSION-ID."
  (let (items)
    (maphash
     (lambda (_ result)
       (when (or (null session-id)
                 (equal session-id (che-code-review-result-session-id result)))
         (push result items)))
     che-code-review--results)
    (sort items (lambda (a b)
                  (> (che-code-review-result-created-at a)
                     (che-code-review-result-created-at b))))))

(defun che-code-review-score (actual expected)
  "Return precision and recall for ACTUAL and EXPECTED finding ids."
  (let* ((actual (delete-dups (copy-sequence actual)))
         (expected (delete-dups (copy-sequence expected)))
         (true (cl-count-if (lambda (id) (member id expected)) actual)))
    (list :precision (if actual (/ (float true) (length actual)) 1.0)
          :recall (if expected (/ (float true) (length expected)) 1.0)
          :true-positive true :reported (length actual)
          :expected (length expected))))

(defun che-code-review--entries ()
  "Return tabulated entries for the current review view."
  (mapcar
   (lambda (finding)
     (list finding
           (vector
            (upcase (symbol-name (che-code-review-finding-severity finding)))
            (format "%s:%d" (che-code-review-finding-path finding)
                    (che-code-review-finding-line finding))
            (che-code-review-finding-title finding)
            (symbol-name (che-code-review-finding-status finding)))))
   (che-code-review-result-findings che-code-review--view-result)))

(define-derived-mode che-code-review-view-mode tabulated-list-mode "Review"
  "Major mode for typed review findings."
  (setq tabulated-list-format
        [("Severity" 10 t) ("Location" 40 t) ("Finding" 72 t)
         ("Status" 12 t)])
  (setq tabulated-list-padding 2
        tabulated-list-entries #'che-code-review--entries)
  (tabulated-list-init-header))

(defun che-code-review-jump ()
  "Jump from the finding at point to its source line."
  (interactive)
  (let ((finding (tabulated-list-get-id)))
    (unless (che-code-review-finding-p finding)
      (user-error "No review finding at point"))
    (find-file
     (expand-file-name (che-code-review-finding-path finding)
                       (che-code-review-result-project-root
                        che-code-review--view-result)))
    (goto-char (point-min))
    (forward-line (1- (che-code-review-finding-line finding)))))

(define-key che-code-review-view-mode-map (kbd "RET") #'che-code-review-jump)

(defun che-code-review-open (result)
  "Open typed review RESULT in a native Emacs view."
  (interactive
   (list (or (car (che-code-review-list))
             (user-error "No review results"))))
  (let ((buffer (get-buffer-create "*che-code-review*")))
    (with-current-buffer buffer
      (che-code-review-view-mode)
      (setq che-code-review--view-result result)
      (tabulated-list-revert))
    (pop-to-buffer buffer)))

(defun che-code-review-current-changes ()
  "Review current project changes and open the typed findings view."
  (interactive)
  (let ((session (or (and (boundp 'che--current-session)
                          che--current-session)
                     (error "No active chat session"))))
    (che-code-review-start
     session "Review the current working tree changes"
     :project-root default-directory
     :on-complete #'che-code-review-open
     :on-error (lambda (message)
                 (message "Code review failed: %s" message)))))

(provide 'che-code-review)
;;; che-code-review.el ends here
