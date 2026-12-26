;;; che-tools.el --- Atomic core tool registry and async dispatcher -*- lexical-binding: t; -*-

;;; Commentary:
;; Registers core tools (`read', `write', `edit', `apply_patch', `bash',
;; `glob', `grep', `todo', `plan_enter', `plan_exit', `self_inspect',
;; `self_operate', `skill_load'), handles spill-on-overflow, and dispatches
;; asynchronously through a single uniform contract.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)
(require 'che-spill)
(require 'che-patch)
(require 'che-skills)
(require 'che-session)
(require 'che-tools-git)
(require 'che-tools-fs)
(require 'che-tools-replace)
(require 'che-tools-bash)
(require 'che-tools-search)
(require 'che-tools-todo)
(require 'che-tools-self)
(require 'che-tools-web)
(require 'che-tools-agent)
(require 'che-tools-memory)

(defun che-tools-workspace-snapshot (cwd before done)
  "Capture the initial Git state in CWD or compare it with BEFORE via DONE."
  (let ((root (or (plist-get before :root)
                  (and (not (file-remote-p cwd))
                       (locate-dominating-file cwd ".git")))))
    (if (not root)
        (progn (funcall done '(:unavailable t)) nil)
      (che-tools-git-snapshot
       cwd root
       (lambda (snapshot)
         (funcall done (if before (che-tools-git-delta before snapshot)
                         (plist-put snapshot :root root))))))))

(defun che-tools--schema (props required)
  "Build compact JSON Schema object for PROPS alist and REQUIRED name list."
  (let ((prop-obj (make-hash-table :test 'equal)))
    (dolist (p props)
      (puthash (car p) (cdr p) prop-obj))
    (list (cons 'type "object")
          (cons 'properties prop-obj)
          (cons 'required (vconcat required)))))

(defun che-tools-review-args (args session)
  "Expand a pending replacement in ARGS for human review in SESSION."
  (if-let* ((id (che-types-alist-get args 'preview_id))
            (plan (che-patch-preview session id)))
      (list (cons 'patch (concat (che-host-json-encode (plist-get plan :args))
                                "\n\n" (plist-get plan :report))))
    args))

(defun che-tools-apply-review (call-id path old new ctx done-fn)
  "Apply an editor review via the same locked edits as the model tools."
  (che-tools-fs-edit
   call-id (list (cons 'path path) (cons 'old_string old) (cons 'new_string new)) ctx
   (lambda (result)
     (setf (che-tool-result-name result) "emacs_apply_diff_review")
     (funcall done-fn result))))

(defun che-tools--skill-load-run (call-id args ctx-plist done-fn)
  "Load a discovered SKILL.md on demand via `skill_load'."
  (let* ((name (or (che-types-alist-get args 'name) ""))
         (entries (plist-get ctx-plist :skills))
         (loaded (and entries (che-skills-load entries name))))
    (if loaded
        (funcall done-fn
                 (che-tool-result-create
                  :call-id call-id :name "skill_load" :ok t
                  :content (format "# Skill: %s\nPath: %s\n\n%s"
                                   (alist-get 'name loaded)
                                   (alist-get 'path loaded)
                                   (alist-get 'content loaded))))
      (funcall done-fn
               (che-tool-result-create
                :call-id call-id :name "skill_load" :ok nil
                :content (format "Skill not found: %s" name))))))

(defun che-tools-default-registry ()
  "Construct hash-table registry of all built-in M0 core `che-tool' structs."
  (let ((reg (make-hash-table :test 'equal)))
    (dolist
        (tl
         (list
          (che-tool-create
           :name "read" :concurrency 'parallel :read-only-p t :risk 'safe
           :description "Read lines from a file or list a directory."
           :parameters-schema (che-tools--schema
                               '(("path" . ((type . "string")))
                                 ("offset" . ((type . "integer")))
                                 ("limit" . ((type . "integer"))))
                               '("path"))
           :fn #'che-tools-fs-read)
          (che-tool-create
           :name "write" :concurrency 'serial :read-only-p nil :risk 'normal
           :description "Create or overwrite a file."
           :parameters-schema (che-tools--schema
                               '(("path" . ((type . "string")))
                                 ("content" . ((type . "string"))))
                               '("path" "content"))
           :fn #'che-tools-fs-write)
          (che-tool-create
           :name "edit" :concurrency 'serial :read-only-p nil :risk 'normal
           :description "Use old_string and new_string, or edits (array of 1-256 replacements against the original). Include unique context or use replace_all. Overlaps fail. Read again after external changes."
           :parameters-schema
           (let ((fields '(("old_string" . ((type . "string") (minLength . 1)))
                           ("new_string" . ((type . "string")))
                           ("replace_all" . ((type . "boolean"))))))
             (che-tools--schema
              (append '(("path" . ((type . "string")))) fields
                      (list (cons "edits"
                                  (list '(type . "array") '(minItems . 1) '(maxItems . 256)
                                        (cons 'items (che-tools--schema fields '("old_string" "new_string")))))))
              '("path")))
           :fn #'che-tools-fs-edit)
          (che-tool-create
           :name "git_check" :concurrency 'serial :read-only-p t :risk 'safe
           :description "Run git diff --check on unstaged tracked changes in the workspace. Set cached=true to check staged changes instead. Excludes untracked files."
           :parameters-schema (che-tools--schema '(("cached" . ((type . "boolean")))) nil)
           :fn #'che-tools-git-check)
          (che-tool-create
           :name "replace_preview" :concurrency 'serial :read-only-p t :risk 'safe
           :description "Preview all literal rules together on Git-tracked files. Returns counts per rule and planned paths. Longest match wins without cascading. For exceptions use identical old_string and new_string in the same request to count and preserve a literal. Optional paths: relative files/directories. rename_files=true includes basenames. Only the latest preview_id is valid. Pass it alone to apply_patch for read-back and residual counts."
           :parameters-schema
           (che-tools--schema
            (list (cons "edits" (list '(type . "array") '(minItems . 1) '(maxItems . 32)
                                      (cons 'items
                                            (che-tools--schema
                                             '(("old_string" . ((type . "string") (minLength . 1)))
                                               ("new_string" . ((type . "string"))))
                                             '("old_string" "new_string")))))
                  '("paths" . ((type . "array") (items . ((type . "string")))))
                  '("rename_files" . ((type . "boolean"))))
            '("edits"))
           :fn #'che-tools-replace-preview)
          (che-tool-create
           :name "apply_patch" :concurrency 'serial :read-only-p nil :risk 'normal
           :description "Use preview_id alone for a reviewed replacement, or patch for a unified diff or *** Begin Patch, *** Update File: path, optional *** Move to: path, @@ with context, -old and +new lines, *** End Patch. Add File uses +lines. Delete File removes a file. Use dry_run=true to preview without writes."
           :parameters-schema (che-tools--schema
                               '(("patch" . ((type . "string")))
                                 ("preview_id" . ((type . "string")))
                                 ("dry_run" . ((type . "boolean")))
                                 ("cwd" . ((type . "string"))))
                               nil)
           :fn #'che-tools-fs-apply-patch)
          (che-tool-create
           :name "bash" :concurrency 'serial :read-only-p nil :risk 'dangerous
           :description "Run a shell command asynchronously via /bin/sh -c."
           :parameters-schema (che-tools--schema
                               '(("command" . ((type . "string")))
                                 ("cwd" . ((type . "string")))
                                 ("timeout" . ((type . "integer")))
                                 ("background" . ((type . "boolean"))))
                               '("command"))
           :fn #'che-tools-bash-run)
          (che-tool-create
           :name "bash_status" :concurrency 'parallel :read-only-p t :risk 'safe
           :description "Inspect status and output tail of a background bash job."
           :parameters-schema (che-tools--schema
                               '(("job_id" . ((type . "string"))))
                               '("job_id"))
           :fn #'che-tools-bash-status-tool)
          (che-tool-create
           :name "bash_kill" :concurrency 'serial :read-only-p nil :risk 'normal
           :description "Terminate a running background bash job."
           :parameters-schema (che-tools--schema
                               '(("job_id" . ((type . "string"))))
                               '("job_id"))
           :fn #'che-tools-bash-kill-tool)
          (che-tool-create
           :name "glob" :concurrency 'parallel :read-only-p t :risk 'safe
           :description "Find files matching a glob pattern. Use an explicit dot component such as .* or .github/** to include hidden paths."
           :parameters-schema (che-tools--schema
                               '(("pattern" . ((type . "string")))
                                 ("path" . ((type . "string"))))
                               '("pattern"))
           :fn #'che-tools-search-glob)
          (che-tool-create
           :name "grep" :concurrency 'parallel :read-only-p t :risk 'safe
           :description "Search a regex or literal=true text. Use files_only=true for a compact list of matching paths. For hidden folders set path to that folder."
           :parameters-schema (che-tools--schema
                               '(("pattern" . ((type . "string")))
                                 ("path" . ((type . "string")))
                                 ("glob" . ((type . "string")))
                                 ("literal" . ((type . "boolean")))
                                 ("ignore_case" . ((type . "boolean")))
                                 ("files_only" . ((type . "boolean"))))
                               '("pattern"))
           :fn #'che-tools-search-grep)
          (che-tool-create
           :name "todo" :concurrency 'serial :read-only-p nil :risk 'safe
           :description "List or update current session checklist items."
           :parameters-schema (che-tools--schema
                               '(("action" . ((type . "string")))
                                 ("items" . ((type . "array"))))
                               '())
           :fn #'che-tools-todo-run)
          (che-tool-create
           :name "plan_enter" :concurrency 'serial :read-only-p nil :risk 'safe
           :description "Switch current session into read-only planning mode."
           :parameters-schema (che-tools--schema
                               '(("reason" . ((type . "string"))))
                               '())
           :fn #'che-tools-plan-enter)
          (che-tool-create
           :name "plan_exit" :concurrency 'serial :read-only-p nil :risk 'normal
           :description "Request approval to resume the permission mode saved by plan_enter."
           :parameters-schema (che-tools--schema nil nil)
           :fn #'che-tools-plan-exit)
          (che-tool-create
           :name "self_inspect" :concurrency 'parallel :read-only-p t :risk 'safe
           :description "Inspect run constraints, modules, or tool interfaces. Use target for explain_capability."
           :parameters-schema (che-tools--schema
                               '(("scope" . ((type . "string")
                                             (enum . ["run" "assembly" "modules" "bindings"
                                                      "capabilities" "interfaces" "explain_capability"
                                                      "session" "traces" "reflect"])))
                                 ("target" . ((type . "string")))
                                 ("limit" . ((type . "integer")))
                                 ("offset" . ((type . "integer"))))
                               '("scope"))
           :fn #'che-tools-self-inspect)
          (che-tool-create
           :name "self_operate" :concurrency 'serial :read-only-p nil :risk 'dangerous
           :description "Invoke a registered runtime self-operation action."
           :parameters-schema (che-tools--schema
                               '(("action" . ((type . "string")))
                                 ("target" . ((type . "string")))
                                 ("params" . ((type . "object")))
                                 ("reason" . ((type . "string"))))
                               '("action" "reason"))
           :fn #'che-tools-self-operate)
          (che-tool-create
           :name "skill_load" :concurrency 'parallel :read-only-p t :risk 'safe
           :description "Load full SKILL.md instructions for an indexed skill."
           :parameters-schema (che-tools--schema
                               '(("name" . ((type . "string"))))
                               '("name"))
           :fn #'che-tools--skill-load-run)
          (che-tool-create
           :name "web_fetch" :concurrency 'parallel :read-only-p t :risk 'safe
           :description "Fetch a URL asynchronously and return cleaned text/Markdown."
           :parameters-schema (che-tools--schema
                               '(("url" . ((type . "string")))
                                 ("raw" . ((type . "boolean"))))
                               '("url"))
           :fn #'che-tools-web-fetch)
          (che-tool-create
           :name "web_search" :concurrency 'parallel :read-only-p t :risk 'safe
           :description "Search the web asynchronously for a query."
           :parameters-schema (che-tools--schema
                               '(("query" . ((type . "string")))
                                 ("limit" . ((type . "integer"))))
                               '("query"))
           :fn #'che-tools-web-search)
          (che-tool-create
           :name "subagent" :concurrency 'serial :read-only-p nil :risk 'normal
           :description "Delegate a bounded task with inherited rules and tools. Use fresh for independent work or prefix-fork for shared history."
           :parameters-schema (che-tools--schema
                               '(("prompt" . ((type . "string")))
                                 ("mode" . ((type . "string"))))
                               '("prompt"))
           :fn #'che-tools-agent-subagent)
          (che-tool-create
           :name "send_message" :concurrency 'serial :read-only-p nil :risk 'normal
           :description "Send a persistent steer/queue/wake message to another session or ACP peer."
           :parameters-schema (che-tools--schema
                               '(("to" . ((type . "string")))
                                 ("text" . ((type . "string")))
                                 ("mode" . ((type . "string"))))
                               '("to" "text"))
           :fn #'che-tools-agent-send-message)
          (che-tool-create
           :name "memory" :concurrency 'serial :read-only-p nil :risk 'safe
           :description "Save, search, list, delete, decay, or rebuild profile-isolated 3-layer memory."
           :parameters-schema (che-tools--schema
                               '(("op" . ((type . "string")))
                                 ("layer" . ((type . "string")))
                                 ("text" . ((type . "string")))
                                 ("query" . ((type . "string")))
                                 ("id" . ((type . "string")))
                                 ("limit" . ((type . "integer")))
                                 ("tags" . ((type . "array")))
                                 ("importance" . ((type . "number")))
                                 ("threshold" . ((type . "number"))))
                               '("op"))
           :fn #'che-tools-memory-run)))
      (puthash (che-tool-name tl) tl reg))
    reg))

(defun che-tools-publisher (registry owner)
  "Return a publisher for OWNER's tools in REGISTRY.
Validate a whole contribution before replacement.  With incremental
publication, retain other tools from this owner.  Withdraw only our
exact instances on cleanup, including tools in private selections."
  (let ((owned (make-hash-table :test 'equal))
        (closed nil))
    (cl-labels
        ((withdraw ()
           (maphash (lambda (name tool)
                      (setf (che-tool-revoked-p tool) t)
                      (when (eq (gethash name registry) tool)
                        (remhash name registry)))
                    owned)
           (clrhash owned)))
      (when owner
        (che-kernel-effect owner "tools:withdraw"
                           (lambda () (setq closed t) (withdraw) t)))
      (lambda (tools &optional incremental)
        (when closed (error "Tool publisher is closed"))
        (let ((batch (make-hash-table :test 'equal)))
          (dolist (tool tools)
            (let* ((name (che-tool-name tool))
                   (current (gethash name registry)))
              (unless (and (stringp name) (not (string-empty-p name))
                           (functionp (che-tool-fn tool)))
                (error "Invalid tool contribution"))
              (when (or (gethash name batch)
                        (and current (not (eq current (gethash name owned)))))
                (error "Tool name conflict: %s" name))
              (puthash name tool batch)))
          (unless incremental (withdraw))
          (maphash
           (lambda (name tool)
             (unless (and incremental (gethash name owned))
               (let ((entry (copy-che-tool tool)))
                 (setf (che-tool-owner entry) owner)
                 (puthash name entry owned)
                 (puthash name entry registry))))
           batch))))))

(defun che-tools-list (registry)
  "Return deterministically sorted list of `che-tool' structs from REGISTRY."
  (let ((acc nil))
    (maphash (lambda (_k v) (unless (che-tool-revoked-p v) (push v acc))) registry)
    (sort acc (lambda (a b) (string< (che-tool-name a) (che-tool-name b))))))

(defun che-tools-names (registry)
  "Return sorted list of tool name strings in REGISTRY."
  (mapcar #'che-tool-name (che-tools-list registry)))

(defun che-tools-register-tool (registry tool)
  "Register or replace `che-tool' TOOL in REGISTRY."
  (puthash (che-tool-name tool) tool registry)
  tool)

(defun che-tools-get (registry name)
  "Fetch `che-tool' named NAME from REGISTRY."
  (let ((tool (gethash name registry)))
    (and tool (not (che-tool-revoked-p tool)) tool)))

(defun che-tools-dispatch (registry tool-call ctx-plist done-fn)
  "Execute TOOL-CALL against REGISTRY with CTX-PLIST and invoke DONE-FN.
Spill large results, using shorter previews for shell and search output."
  (let* ((call-id (che-tool-call-id tool-call))
         (name (che-tool-call-name tool-call))
         (args (che-tool-call-arguments tool-call))
         (tl (che-tools-get registry name))
         (session (plist-get ctx-plist :session))
         (session-dir (or (plist-get ctx-plist :session-dir)
                          (and session (che-session-dir session)))))
    (if (null tl)
        (progn
          (funcall done-fn
                   (che-tool-result-create
                    :call-id call-id :name name :ok nil
                    :content (format "Unknown tool: %s" name)))
          (list :cancel #'ignore))
      (funcall (che-tool-fn tl)
               call-id args ctx-plist
               (lambda (res)
                 (let ((spilled (che-spill-process
                                 (che-tool-result-content res)
                                 session-dir call-id
                                 (when session-dir
                                   (min (or (plist-get ctx-plist :inline-limit)
                                            che-spill-threshold-chars)
                                        (cond ((member name '("bash" "grep" "glob")) 2048)
                                              ((equal name "read") 8192)
                                              (t che-spill-threshold-chars)))))))
                   (setf (che-tool-result-content res) (plist-get spilled :text))
                   (setf (che-tool-result-spill-path res) (plist-get spilled :path))
                   (when (plist-get spilled :spilled)
                     (setf (che-tool-result-truncated-p res) t))
                   (funcall done-fn res)))))))

(defun che-tools-entry ()
  "Return the tools service declaration for the assembly loader."
  (let ((registry (che-tools-default-registry)))
    (list :name 'tools
          :purpose "Publish and dispatch tools and limit result size."
          :provides '(tools)
          :requires '(spill skills session self-model)
          :activate
          (lambda (_fiber)
            (list
             (cons 'tools
                   (lambda (op &rest args)
                     (pcase op
                       ('list (che-tools-list registry))
                       ('names (che-tools-names registry))
                       ('get (apply #'che-tools-get registry args))
                       ('publisher (apply #'che-tools-publisher registry args))
                       ('register (apply #'che-tools-register-tool registry args))
                       ('dispatch-in (apply #'che-tools-dispatch args))
                       ('dispatch (apply #'che-tools-dispatch registry args))
                       ('registry registry)
                       (_ (error "Unknown tools op: %S" op))))))))))

(provide 'che-tools)
;;; che-tools.el ends here
