;;; chat-tool-vcs.el --- Typed read-only VCS tools -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Common Git inspection is exposed as two closed Agent operations.  Commands
;; are assembled from validated fields, run through a durable isolation backend
;; and return bounded domain data.  Remote metadata never returns raw targets;
;; an outbound ref query accepts only a configured remote name and consumes the
;; exact outer approval receipt before network access is enabled.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url-parse)
(require 'chat-execution)
(require 'chat-files)
(require 'chat-session)
(require 'chat-tool-forge)

(defvar chat-tool-caller-current-session nil)
(defvar chat-tool-caller-current-state-session nil)
(defvar chat-approval-current-receipt nil)

(defgroup chat-tool-vcs nil
  "Typed read-only version-control inspection."
  :group 'chat)

(defcustom chat-tool-vcs-timeout 15
  "Maximum seconds for one local VCS inspection."
  :type 'integer
  :group 'chat-tool-vcs)

(defcustom chat-tool-vcs-network-timeout 30
  "Maximum seconds for one outbound VCS ref query."
  :type 'integer
  :group 'chat-tool-vcs)

(defcustom chat-tool-vcs-output-max-bytes (* 1024 1024)
  "Maximum stdout or stderr bytes retained by one VCS inspection."
  :type 'integer
  :group 'chat-tool-vcs)

(defconst chat-tool-vcs--query-operations
  '("status" "history" "diff" "refs")
  "Closed query operations accepted by `vcs_query'.")

(defconst chat-tool-vcs--remote-operations '("inspect" "refs")
  "Closed remote operations accepted by `vcs_remote'.")

(defconst chat-tool-vcs--environment-keys
  '("PATH" "LANG" "LC_ALL" "LC_CTYPE" "TMPDIR"
    "GIT_CONFIG_GLOBAL" "GIT_CONFIG_SYSTEM" "GIT_OPTIONAL_LOCKS"
    "GIT_TERMINAL_PROMPT" "GIT_ASKPASS" "GIT_EXTERNAL_DIFF")
  "Environment keys explicitly available to read-only Git execution.")

(defun chat-tool-vcs--argument (arguments name)
  "Return from ARGUMENTS the value named NAME."
  (or (cdr (assoc name arguments))
      (cdr (assq (intern name) arguments))))

(defun chat-tool-vcs--check-fields (arguments allowed)
  "Require ARGUMENTS to contain each field at most once and only ALLOWED fields."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (entry arguments)
      (let ((name (if (symbolp (car entry))
                      (symbol-name (car entry))
                    (car entry))))
        (unless (and (stringp name) (member name allowed))
          (error "Unknown VCS field: %s" name))
        (when (gethash name seen)
          (error "Duplicate VCS field: %s" name))
        (puthash name t seen)))))

(defun chat-tool-vcs--state-session ()
  "Return the durable session whose repository is being inspected."
  (or chat-tool-caller-current-state-session
      chat-tool-caller-current-session))

(defun chat-tool-vcs--directory (arguments)
  "Return the canonical allowed directory selected by ARGUMENTS."
  (let* ((session (chat-tool-vcs--state-session))
         (requested (chat-tool-vcs--argument arguments "directory"))
         (directory
          (or requested
              (and (chat-session-p session)
                   (chat-session-working-directory session))
              default-directory)))
    (unless (and (stringp directory) (file-directory-p directory))
      (error "VCS directory does not exist: %s" directory))
    (setq directory (file-name-as-directory
                     (file-truename (expand-file-name directory))))
    (when (bound-and-true-p chat-tool-caller-current-session)
      (chat-files--safe-path-p directory))
    directory))

(defun chat-tool-vcs--repository-root (directory)
  "Return the canonical Git root containing DIRECTORY."
  (let ((root (locate-dominating-file directory ".git")))
    (unless root
      (error "Directory is not inside a Git repository: %s" directory))
    (setq root (file-name-as-directory (file-truename root)))
    (when (bound-and-true-p chat-tool-caller-current-session)
      (chat-files--safe-path-p root))
    root))

(defun chat-tool-vcs--metadata-text (file label)
  "Return bounded one-line Git metadata from FILE identified by LABEL."
  (let ((value
         (with-temp-buffer
           (insert-file-contents-literally file nil 0 4097)
           (when (> (buffer-size) 4096)
             (error "Git %s metadata exceeds 4096 bytes: %s" label file))
           (string-trim (buffer-string)))))
    (unless (and (not (string-empty-p value))
                 (not (string-match-p "[\n\r\0]" value)))
      (error "Invalid Git %s metadata in %s" label file))
    value))

(defun chat-tool-vcs--git-file-target (file base label)
  "Return canonical directory named by Git metadata FILE relative to BASE.
LABEL identifies the field in deterministic failures."
  (let ((value (chat-tool-vcs--metadata-text file label)))
    (let ((target (expand-file-name value base)))
      (unless (file-directory-p target)
        (error "Git %s directory does not exist: %s" label target))
      (file-name-as-directory (file-truename target)))))

(defun chat-tool-vcs--metadata-roots (root)
  "Return exact external Git metadata roots required by ROOT.

A normal checkout keeps `.git' inside ROOT and needs no additional read root.
A linked worktree or submodule uses a `.git' file whose gitdir and optional
commondir may live outside ROOT; both are frozen into the normalized plan."
  (let ((marker (expand-file-name ".git" root)))
    (cond
     ((file-directory-p marker) nil)
     ((file-regular-p marker)
      (let* ((line (chat-tool-vcs--metadata-text marker ".git"))
             (gitdir-value
              (and (string-match "\\`gitdir:[[:space:]]*\\(.+\\)\\'" line)
                   (match-string 1 line)))
             (_valid
              (unless gitdir-value
                (error "Invalid linked-worktree .git file: %s" marker)))
             (git-dir
              (let ((target (expand-file-name gitdir-value root)))
                (unless (file-directory-p target)
                  (error "Linked-worktree gitdir does not exist: %s" target))
                (file-name-as-directory (file-truename target))))
             (commondir-file (expand-file-name "commondir" git-dir))
             (common-dir
              (and (file-regular-p commondir-file)
                   (chat-tool-vcs--git-file-target
                    commondir-file git-dir "commondir"))))
        (delete-dups (delq nil (list git-dir common-dir)))))
     (t
      (error "Git metadata marker does not exist: %s" marker)))))

(defun chat-tool-vcs--revision (value)
  "Validate optional Git revision VALUE without accepting option syntax."
  (when value
    (unless (and (stringp value)
                 (string-match-p
                  "\\`[[:alnum:]][[:alnum:]._/{}@~^:+-]*\\'" value)
                 (not (string-prefix-p "-" value)))
      (error "Invalid VCS revision: %s" value)))
  value)

(defun chat-tool-vcs--limit (value)
  "Return VALUE as a bounded query limit."
  (let ((limit (or value 20)))
    (unless (and (integerp limit) (<= 1 limit) (<= limit 100))
      (error "VCS limit must be an integer from 1 to 100"))
    limit))

(defun chat-tool-vcs--remote-name (value)
  "Return validated configured remote name VALUE.

URLs, paths and option syntax are deliberately outside this grammar."
  (unless (and (stringp value)
               (string-match-p
                "\\`[[:alnum:]][[:alnum:]_.-]*\\'" value)
               (not (string-prefix-p "-" value)))
    (error "VCS remote must be a configured remote name"))
  value)

(defun chat-tool-vcs--remote-target-digest (root remote)
  "Return a secret-safe digest of configured REMOTE targets under ROOT."
  (let ((default-directory root)
        (process-environment (chat-tool-vcs--environment)))
    (with-temp-buffer
      (let ((status
             (process-file
              "git" nil t nil "--no-pager"
              "-c" "credential.helper="
              "-c" "core.askPass="
              "-C" root "remote" "get-url" "--all" remote)))
        (unless (zerop status)
          (error "VCS remote is not configured: %s" remote))
        (let ((targets (sort (delete-dups
                              (split-string (buffer-string) "\n" t))
                             #'string<)))
          (unless targets
            (error "VCS remote has no configured target: %s" remote))
          (secure-hash 'sha256 (prin1-to-string targets)))))))

(defun chat-tool-vcs--paths (root value)
  "Return VALUE as canonical project-relative paths under ROOT."
  (when value
    (let ((items (cond ((vectorp value) (append value nil))
                       ((listp value) value)
                       (t (error "VCS paths must be an array")))))
      (mapcar
       (lambda (path)
         (unless (and (stringp path) (not (string-empty-p path)))
           (error "VCS paths must contain non-empty strings"))
         (let ((absolute (file-truename (expand-file-name path root))))
           (unless (or (equal (file-name-as-directory absolute) root)
                       (file-in-directory-p absolute root))
             (error "VCS path is outside the repository: %s" path))
           (file-relative-name absolute root)))
       items))))

(defun chat-tool-vcs--digest (plan)
  "Return a stable digest for normalized VCS PLAN."
  (secure-hash 'sha256
               (encode-coding-string (prin1-to-string plan) 'utf-8)))

(defun chat-tool-vcs--query-plan (arguments)
  "Normalize `vcs_query' ARGUMENTS into a closed plan."
  (chat-tool-vcs--check-fields
   arguments '("operation" "directory" "revision" "paths" "limit"))
  (let* ((action (chat-tool-vcs--argument arguments "operation"))
         (directory (chat-tool-vcs--directory arguments))
         (root (chat-tool-vcs--repository-root directory))
         (revision (chat-tool-vcs--revision
                    (chat-tool-vcs--argument arguments "revision")))
         (paths (chat-tool-vcs--paths
                 root (chat-tool-vcs--argument arguments "paths")))
         (limit (chat-tool-vcs--limit
                 (chat-tool-vcs--argument arguments "limit"))))
    (unless (member action chat-tool-vcs--query-operations)
      (error "Unknown VCS query operation: %s" action))
    (when (and paths (not (equal action "diff")))
      (error "VCS paths are supported only by diff"))
    (when (and revision (not (member action '("history" "diff"))))
      (error "VCS revision is supported only by history and diff"))
    (when (and (chat-tool-vcs--argument arguments "limit")
               (not (member action '("history" "refs"))))
      (error "VCS limit is supported only by history and refs"))
    (let ((plan `((operation . ,(concat "vcs.query." action))
                  (action . ,action)
                  (repositoryRoot . ,root)
                  (gitMetadataRoots . ,(chat-tool-vcs--metadata-roots root))
                  (revision . ,revision)
                  (paths . ,paths)
                  (limit . ,limit))))
      (append plan `((digest . ,(chat-tool-vcs--digest plan)))))))

(defun chat-tool-vcs--remote-plan (arguments)
  "Normalize `vcs_remote' ARGUMENTS into a closed remote plan."
  (chat-tool-vcs--check-fields
   arguments '("operation" "directory" "remote" "limit"))
  (let* ((action (chat-tool-vcs--argument arguments "operation"))
         (directory (chat-tool-vcs--directory arguments))
         (root (chat-tool-vcs--repository-root directory))
         (remote-value (chat-tool-vcs--argument arguments "remote"))
         (remote (and remote-value
                      (chat-tool-vcs--remote-name remote-value)))
         (limit-value (chat-tool-vcs--argument arguments "limit")))
    (unless (member action chat-tool-vcs--remote-operations)
      (error "Unknown VCS remote operation: %s" action))
    (when (and (equal action "inspect") (or remote-value limit-value))
      (error "VCS remote and limit are supported only by refs"))
    (when (and (equal action "refs") (null remote))
      (error "VCS remote refs requires a configured remote name"))
    (let ((plan `((operation . ,(concat "vcs.remote." action))
                  (action . ,action)
                  (repositoryRoot . ,root)
                  (gitMetadataRoots . ,(chat-tool-vcs--metadata-roots root))
                  (remote . ,remote)
                  (remoteTargetDigest
                   . ,(and remote
                           (chat-tool-vcs--remote-target-digest root remote)))
                  (limit . ,(and (equal action "refs")
                                 (chat-tool-vcs--limit limit-value)))
                  (network . ,(if (equal action "refs") t :json-false)))))
      (append plan `((digest . ,(chat-tool-vcs--digest plan)))))))

(defun chat-tool-vcs--validate-prepared-plan (tool plan)
  "Return PLAN when it is exactly reproducible for TOOL, otherwise reject it."
  (unless (listp plan)
    (error "Normalized VCS plan must be an object"))
  (let* ((action (alist-get 'action plan))
         (root (alist-get 'repositoryRoot plan))
         (expected
          (pcase (chat-forged-tool-id tool)
            ('vcs_query
             (chat-tool-vcs--query-plan
              (append
               `(("operation" . ,action) ("directory" . ,root))
               (when (alist-get 'revision plan)
                 `(("revision" . ,(alist-get 'revision plan))))
               (when (alist-get 'paths plan)
                 `(("paths" . ,(alist-get 'paths plan))))
               (when (member action '("history" "refs"))
                 `(("limit" . ,(alist-get 'limit plan)))))))
            ('vcs_remote
             (chat-tool-vcs--remote-plan
              (append
               `(("operation" . ,action) ("directory" . ,root))
               (when (alist-get 'remote plan)
                 `(("remote" . ,(alist-get 'remote plan))))
               (when (equal action "refs")
                 `(("limit" . ,(alist-get 'limit plan)))))))
            (_ (error "Unsupported typed VCS tool: %s"
                      (chat-forged-tool-id tool))))))
    (unless (equal plan expected)
      (error "Normalized VCS plan does not match the closed grammar"))
    plan))

(defun chat-tool-vcs--plan (tool call)
  "Return normalized plan for TOOL and CALL."
  (let* ((arguments (plist-get call :arguments))
         (prepared (chat-tool-vcs--argument arguments "__normalized_plan")))
    (or (and prepared (chat-tool-vcs--validate-prepared-plan tool prepared))
        (pcase (chat-forged-tool-id tool)
          ('vcs_query (chat-tool-vcs--query-plan arguments))
          ('vcs_remote (chat-tool-vcs--remote-plan arguments))
          (_ (error "Unsupported typed VCS tool: %s"
                    (chat-forged-tool-id tool)))))))

(defun chat-tool-vcs--prepare (tool call)
  "Normalize CALL and bind its exact operation before execution."
  (let* ((plan (chat-tool-vcs--plan tool call))
         (derived (copy-chat-forged-tool tool)))
    (setf (chat-forged-tool-effects derived)
          (if (eq (alist-get 'network plan) t) '(read outbound) '(read))
          (chat-forged-tool-parameters derived)
          '((:name "__normalized_plan" :type "object" :required t)))
    (list :tool derived
          :call (list :id (plist-get call :id)
                      :name (symbol-name (chat-forged-tool-id tool))
                      :arguments `(("__normalized_plan" . ,plan))))))

(defun chat-tool-vcs--resources (call)
  "Return the exact repository resource read by CALL."
  (let* ((name (plist-get call :name))
         (tool (or (chat-tool-forge-get
                    (if (symbolp name) name (intern name)))
                   (error "Unknown VCS tool: %s" (plist-get call :name))))
         (plan (chat-tool-vcs--plan tool call))
         (root (alist-get 'repositoryRoot plan))
         (remote (alist-get 'remote plan))
         (target-digest (alist-get 'remoteTargetDigest plan)))
    (append
     (list (list :resource (concat "repository:"
                                   (secure-hash 'sha256 root))
                 :mode 'read))
     (when remote
       (list (list :resource (concat "remote:" target-digest)
                   :mode 'read))))))

(defun chat-tool-vcs--environment ()
  "Return the explicit environment for non-interactive local Git reads."
  (let ((values
         `(("GIT_CONFIG_GLOBAL" . ,null-device)
           ("GIT_CONFIG_SYSTEM" . ,null-device)
           ("GIT_OPTIONAL_LOCKS" . "0")
           ("GIT_TERMINAL_PROMPT" . "0")
           ("GIT_ASKPASS" . "")
           ("GIT_EXTERNAL_DIFF" . "")))
        result)
    (dolist (key '("PATH" "LANG" "LC_ALL" "LC_CTYPE" "TMPDIR"))
      (when-let* ((value (getenv key)))
        (push (concat key "=" value) result)))
    (dolist (entry values)
      (push (concat (car entry) "=" (cdr entry)) result))
    (nreverse result)))

(defun chat-tool-vcs--command (plan)
  "Return one exact Git argv vector for PLAN."
  (let* ((root (alist-get 'repositoryRoot plan))
         (action (alist-get 'action plan))
         (common (list "git" "--no-pager"
                       "-c" "color.ui=false"
                       "-c" "credential.helper="
                       "-c" "core.askPass="
                       "-c" "core.fsmonitor=false"
                       "-c" "core.untrackedCache=false"
                       "-c" "diff.external="
                       "-C" root)))
    (append
     common
     (pcase action
       ("status"
        '("status" "--porcelain=v1" "-z" "--branch"
          "--untracked-files=all"))
       ("history"
        (append
         (list "log" "-z" "--no-show-signature"
               (format "--max-count=%d" (alist-get 'limit plan))
               "--format=%H%x00%P%x00%aN%x00%aI%x00%s%x00")
         (when-let* ((revision (alist-get 'revision plan))) (list revision))
         '("--")))
       ("diff"
        (append '("diff" "--no-ext-diff" "--no-textconv" "--no-color"
                  "--unified=3")
                (when-let* ((revision (alist-get 'revision plan)))
                  (list revision))
                '("--")
                (alist-get 'paths plan)))
       ("refs"
        (if (equal (alist-get 'operation plan) "vcs.remote.refs")
            (list "ls-remote" "--refs" "--quiet" "--sort=refname"
                  (alist-get 'remote plan))
          (list "for-each-ref"
                (format "--count=%d" (alist-get 'limit plan))
                "--sort=-committerdate"
                "--format=%(refname)%09%(objectname)%09%(objecttype)%09%(upstream:short)"
                "refs/heads" "refs/remotes" "refs/tags")))
       ("inspect" '("remote" "-v"))
       (_ (error "Unsupported normalized VCS action: %s" action))))))

(defun chat-tool-vcs--decode (bytes)
  "Decode Git output BYTES as UTF-8 without signaling on invalid input."
  (decode-coding-string bytes 'utf-8 t))

(defun chat-tool-vcs--status-result (text)
  "Parse porcelain status TEXT into stable domain data."
  (let ((records (split-string text "\0" t)) branch entries)
    (while records
      (let ((record (pop records)))
        (if (string-prefix-p "## " record)
            (setq branch (substring record 3))
          (when (< (length record) 3)
            (error "Malformed Git status record"))
          (let* ((index (substring record 0 1))
                 (worktree (substring record 1 2))
                 (path (substring record 3))
                 (renamep (or (member index '("R" "C"))
                              (member worktree '("R" "C"))))
                 (original (and renamep (pop records))))
            (push `((index . ,index)
                    (worktree . ,worktree)
                    (path . ,path)
                    (originalPath . ,original))
                  entries)))))
    `((branch . ,branch)
      (clean . ,(if entries :json-false t))
      (entries . ,(nreverse entries)))))

(defun chat-tool-vcs--history-result (text)
  "Parse NUL-delimited Git history TEXT."
  (let ((fields (split-string text "\0" nil)) commits)
    (while (and fields (not (string-empty-p (car fields))))
      (when (< (length fields) 6)
        (error "Malformed Git history output"))
      (let ((commit (pop fields))
            (parents (pop fields))
            (author (pop fields))
            (date (pop fields))
            (subject (pop fields)))
        (pop fields)
        (push `((commit . ,commit)
                (parents . ,(if (string-empty-p parents)
                                nil
                              (split-string parents " " t)))
                (author . ,author)
                (authoredAt . ,date)
                (subject . ,subject))
              commits)))
    (nreverse commits)))

(defun chat-tool-vcs--ref-kind (name)
  "Return a stable ref kind for full ref NAME."
  (cond ((string-prefix-p "refs/heads/" name) "branch")
        ((string-prefix-p "refs/remotes/" name) "remote")
        ((string-prefix-p "refs/tags/" name) "tag")
        (t "other")))

(defun chat-tool-vcs--refs-result (text)
  "Parse line-oriented Git ref TEXT."
  (mapcar
   (lambda (line)
     (let ((fields (split-string line "\t" nil)))
       (unless (>= (length fields) 3)
         (error "Malformed Git ref output"))
       `((name . ,(nth 0 fields))
         (kind . ,(chat-tool-vcs--ref-kind (nth 0 fields)))
         (object . ,(nth 1 fields))
         (objectType . ,(nth 2 fields))
         (upstream . ,(nth 3 fields)))))
   (split-string text "\n" t)))

(defun chat-tool-vcs--remote-refs-result (text limit)
  "Parse remote ref TEXT and retain at most LIMIT structured rows."
  (let (refs (returned 0) (omitted 0))
    (dolist (line (split-string text "\n" t))
      (let ((fields (split-string line "\t" nil)))
        (unless (= (length fields) 2)
          (error "Malformed Git remote ref output"))
        (if (< returned limit)
            (progn
              (push `((name . ,(nth 1 fields))
                      (kind . ,(chat-tool-vcs--ref-kind (nth 1 fields)))
                      (object . ,(nth 0 fields)))
                    refs)
              (cl-incf returned))
          (cl-incf omitted))))
    `((refs . ,(nreverse refs))
      (returned . ,returned)
      (omitted . ,omitted))))

(defun chat-tool-vcs--remote-target (raw)
  "Return secret-safe metadata for remote target RAW."
  (let ((digest (secure-hash 'sha256 raw)))
    (cond
     ((string-match-p "\\`[[:alpha:]][[:alnum:]+.-]*://" raw)
      (let* ((url (url-generic-parse-url raw))
             (scheme (downcase (or (url-type url) "unknown")))
             (localp (equal scheme "file"))
             (path (replace-regexp-in-string
                    "[?#].*\\'" "" (or (url-filename url) "")))
             (redacted (or (url-user url) (url-password url)
                           (string-match-p "[?#]" raw))))
        (if localp
            `((transport . "local") (targetDigest . ,digest)
              (credentialsRedacted . ,(and redacted t)))
          `((transport . ,scheme)
            (host . ,(url-host url))
            (path . ,path)
            (targetDigest . ,digest)
            (credentialsRedacted . ,(and redacted t))))))
     ((string-match "\\`\\(?:[^@/:]+@\\)?\\([^/:]+\\):\\(.+\\)\\'" raw)
      `((transport . "ssh")
        (host . ,(match-string 1 raw))
        (path . ,(match-string 2 raw))
        (targetDigest . ,digest)
        (credentialsRedacted . ,(and (string-match-p "@" raw) t))))
     ((or (file-name-absolute-p raw)
          (string-prefix-p "./" raw)
          (string-prefix-p "../" raw))
      `((transport . "local") (targetDigest . ,digest)
        (credentialsRedacted . :json-false)))
     (t
      `((transport . "other") (targetDigest . ,digest)
        (credentialsRedacted . :json-false))))))

(defun chat-tool-vcs--remote-result (text)
  "Parse `git remote -v' TEXT without returning raw remote URLs."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (line (split-string text "\n" t))
      (unless (string-match
               "\\`\\([^[:space:]]+\\)[[:space:]]+\\(.+\\)[[:space:]]+(\\(fetch\\|push\\))\\'"
               line)
        (error "Malformed Git remote output"))
      (let* ((name (match-string 1 line))
             (raw-target (match-string 2 line))
             (kind (intern (concat (match-string 3 line) "Targets")))
             (target (chat-tool-vcs--remote-target raw-target))
             (entry (or (gethash name table)
                        `((name . ,name)
                          (fetchTargets)
                          (pushTargets)))))
        (setcdr (assq kind entry)
                (delete-dups (append (cdr (assq kind entry)) (list target))))
        (puthash name entry table)))
    (let (remotes)
      (maphash (lambda (_name entry) (push entry remotes)) table)
      (sort remotes (lambda (left right)
                      (string< (alist-get 'name left)
                               (alist-get 'name right)))))))

(defun chat-tool-vcs--parse-result (plan stdout truncated)
  "Return domain result for PLAN, STDOUT and TRUNCATED state."
  (let* ((action (alist-get 'action plan))
         (text (chat-tool-vcs--decode stdout))
         (data
          (pcase action
            ("status"
             (when truncated (error "VCS status output exceeded its bound"))
             (chat-tool-vcs--status-result text))
            ("history"
             (when truncated (error "VCS history output exceeded its bound"))
             (chat-tool-vcs--history-result text))
            ("diff" `((text . ,text) (truncated . ,(and truncated t))))
            ("refs"
             (when truncated (error "VCS refs output exceeded its bound"))
             (if (equal (alist-get 'operation plan) "vcs.remote.refs")
                 (chat-tool-vcs--remote-refs-result
                  text (alist-get 'limit plan))
               (chat-tool-vcs--refs-result text)))
            ("inspect"
             (when truncated (error "VCS remote output exceeded its bound"))
             (chat-tool-vcs--remote-result text))
            (_ (error "Unsupported VCS result action: %s" action)))))
    `((operation . ,(alist-get 'operation plan))
      (digest . ,(alist-get 'digest plan))
      (repositoryRoot . ,(alist-get 'repositoryRoot plan))
      ,@(when-let* ((remote (alist-get 'remote plan)))
          `((remote . ,remote)))
      (data . ,data))))

(defun chat-tool-vcs--execution-request (plan receipt)
  "Build a durable isolated request for normalized PLAN and RECEIPT."
  (let* ((root (alist-get 'repositoryRoot plan))
         (networkp (eq (alist-get 'network plan) t))
         (policy (if networkp 'network-inspect 'inspect)))
    (when (and networkp
               (not (equal
                     (alist-get 'remoteTargetDigest plan)
                     (chat-tool-vcs--remote-target-digest
                      root (alist-get 'remote plan)))))
      (signal 'chat-execution-invalid-request
              (list "configured VCS remote changed after approval"
                    (alist-get 'remote plan))))
    (when (and networkp (not (chat-authorization-receipt-p receipt)))
      (signal 'chat-execution-network-authorization-required
              (list (alist-get 'operation plan))))
    (chat-execution-request-from-context
     (chat-tool-vcs--command plan)
     :backend (chat-execution-backend-for-policy policy)
     :directory root
     :environment (chat-tool-vcs--environment)
     :environment-keys chat-tool-vcs--environment-keys
     :session-id (and networkp
                      (chat-authorization-receipt-session-id receipt))
     :task-id (and networkp
                   (chat-authorization-receipt-task-id receipt))
     :policy policy
     :read-roots (cons root (alist-get 'gitMetadataRoots plan))
     :network networkp
     :require-process-tree-cleanup t
     :idempotency 'read-only
     :timeout (if networkp
                  chat-tool-vcs-network-timeout
                chat-tool-vcs-timeout)
     :metadata `((kind . "typed-vcs-query")
                 (operation . ,(alist-get 'operation plan))
                 (operationDigest . ,(alist-get 'digest plan))))))

(defun chat-tool-vcs--run-async (arguments success error-callback)
  "Execute normalized VCS ARGUMENTS and invoke SUCCESS or ERROR-CALLBACK."
  (let* ((plan (car arguments))
         (receipt chat-approval-current-receipt)
         (stdout "")
         (stderr "")
         (truncated nil)
         (finished nil)
         (main-finished nil)
         (stderr-finished nil)
         stderr-process record)
    (cl-labels
        ((capture
          (stream chunk)
          (let* ((current (if (eq stream 'stdout) stdout stderr))
                 (remaining (- chat-tool-vcs-output-max-bytes
                               (string-bytes current))))
            (if (<= remaining 0)
                (setq truncated t)
              (let ((piece (if (> (string-bytes chunk) remaining)
                               (substring chunk 0 (min remaining (length chunk)))
                             chunk)))
                (if (eq stream 'stdout)
                    (setq stdout (concat stdout piece))
                  (setq stderr (concat stderr piece)))
                (when (< (length piece) (length chunk))
                  (setq truncated t))))))
         (cleanup
          ()
          (when (and stderr-process (process-live-p stderr-process))
            (delete-process stderr-process)))
         (maybe-complete
          ()
          (when (and (not finished) main-finished stderr-finished)
            (setq finished t)
            (unwind-protect
                (condition-case err
                    (if (eq (chat-execution-record-status record) 'completed)
                        (funcall success
                                 (chat-tool-vcs--parse-result
                                  plan stdout truncated))
                      (funcall error-callback
                               (format "VCS operation %s failed: %s"
                                       (alist-get 'operation plan)
                                       (string-trim
                                        (chat-tool-vcs--decode stderr)))))
                  (error
                   (funcall error-callback (error-message-string err))))
              (cleanup))))
         (complete-main
          (process _event)
          (unless (process-live-p process)
            (setq main-finished t)
            (maybe-complete)))
         (complete-stderr
          (process _event)
          (unless (process-live-p process)
            (setq stderr-finished t)
            (maybe-complete))))
      (condition-case err
          (progn
            (setq stderr-process
                  (make-pipe-process
                   :name "chat-vcs-stderr" :noquery t
                   :coding '(no-conversion . no-conversion)
                   :filter (lambda (_process chunk) (capture 'stderr chunk))
                   :sentinel #'complete-stderr))
            (let ((request (chat-tool-vcs--execution-request plan receipt)))
              (when (eq (alist-get 'network plan) t)
                (chat-execution-claim-network-authorization request receipt))
              (setq record
                    (chat-execution-start
                     request
                     :name "chat-vcs"
                     :stderr stderr-process
                     :connection-type 'pipe
                     :coding '(no-conversion . no-conversion)
                     :filter (lambda (_process chunk) (capture 'stdout chunk))
                     :sentinel #'complete-main)))
            (list :cancel
                  (lambda ()
                    (unless finished
                      (setq finished t)
                      (when (chat-execution-live-p record)
                        (chat-execution-cancel record "VCS query cancelled"))
                      (cleanup)))
                  :record record))
        (error
         (setq finished t)
         (cleanup)
         (funcall error-callback (error-message-string err))
         nil)))))

(defun chat-tool-vcs-register-built-in-tools ()
  "Register the Agent-visible typed VCS query tools."
  (chat-tool-forge-register
   (make-chat-forged-tool
    :id 'vcs_query
    :name "VCS Query"
    :description
    (concat "Read bounded local Git status, history, diff or refs. Pass fields, "
            "not a shell command; revision cannot be option syntax and paths "
            "must stay inside the repository.")
    :language 'elisp
    :parameters
    '((:name "operation" :type "string" :required t
       :enum ("status" "history" "diff" "refs"))
      (:name "directory" :type "string" :required nil)
      (:name "revision" :type "string" :required nil)
      (:name "paths" :type "array" :required nil
       :items ((type . "string")))
      (:name "limit" :type "integer" :required nil :minimum 1 :maximum 100))
    :owner 'vcs :sensitivity 'project :effects '(read)
    :prepare-function #'chat-tool-vcs--prepare
    :async-function #'chat-tool-vcs--run-async
    :resource-function #'chat-tool-vcs--resources
    :is-active t :version "1.0.0"))
  (chat-tool-forge-register
   (make-chat-forged-tool
    :id 'vcs_remote
    :name "VCS Remote"
    :description
    (concat "Inspect secret-safe local Git remote metadata, or query bounded "
            "refs from an exact configured remote name. Remote refs use "
            "isolated outbound access without credential helpers; raw URLs, "
            "paths and option syntax are rejected.")
    :language 'elisp
    :parameters
    '((:name "operation" :type "string" :required t
       :enum ("inspect" "refs"))
      (:name "directory" :type "string" :required nil)
      (:name "remote" :type "string" :required nil)
      (:name "limit" :type "integer" :required nil :minimum 1 :maximum 100))
    :owner 'vcs :sensitivity 'project :effects '(read)
    :prepare-function #'chat-tool-vcs--prepare
    :async-function #'chat-tool-vcs--run-async
    :resource-function #'chat-tool-vcs--resources
    :is-active t :version "1.0.0")))

(chat-tool-vcs-register-built-in-tools)

(provide 'chat-tool-vcs)
;;; chat-tool-vcs.el ends here
