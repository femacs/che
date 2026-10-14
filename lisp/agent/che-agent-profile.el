;;; che-agent-profile.el --- Composable, auditable agent profiles -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Agent profiles select role instructions, model facts, skills, tool
;; authority, approval strictness, and run budgets.  Resolution produces one
;; immutable snapshot before a run begins.  The snapshot is kept on the run
;; and projected into the session event stream without persisting prompt text.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'che-approval)
(require 'che-extension-trust)
(require 'che-model-capabilities)
(require 'che-session)
(require 'che-skill)

(defgroup che-agent-profile nil
  "Composable role declarations for agent runs."
  :group 'chat)

(defconst che-agent-profile-manifest-fields
  '(id revision extends instructions provider model capabilityRequirements
       skills tools disabledTools approvalMode maxSteps contextBudget
       subagentLimit background)
  "Allowed fields in one agent profile manifest.")

(defconst che-agent-profile-manifest-required-fields
  '(id revision instructions)
  "Required fields in one agent profile manifest.")

(define-error 'che-agent-profile-cycle
  "Agent profile inheritance cycle")
(define-error 'che-agent-profile-capability-mismatch
  "Agent profile model capability mismatch")
(define-error 'che-agent-profile-authority-expansion
  "Agent profile or skill would expand session authority")

(defcustom che-agent-profile-user-directory
  (expand-file-name "agents/" (expand-file-name "~/.che/"))
  "Directory containing user agent profile manifests."
  :type 'directory
  :group 'che-agent-profile)

(defcustom che-agent-profile-project-directory-name ".chat/agents"
  "Project-relative directory containing agent profile manifests."
  :type 'string
  :group 'che-agent-profile)

(defcustom che-agent-profile-additional-directories nil
  "Additional agent profile directories, in increasing priority order."
  :type '(repeat directory)
  :group 'che-agent-profile)

(defcustom che-agent-profile-manifest-max-bytes (* 256 1024)
  "Maximum accepted size of one agent profile manifest."
  :type 'integer
  :group 'che-agent-profile)

(defcustom che-agent-profile-instructions-max-chars (* 128 1024)
  "Maximum merged role and skill instruction text for one run."
  :type 'integer
  :group 'che-agent-profile)

(defconst che-agent-profile-audit-tool-limit 128
  "Maximum tool ids retained in one resolved profile audit snapshot.")

(cl-defstruct
    (che-agent-profile
     (:constructor
      che-agent-profile-create
      (&key id revision extends instructions provider model
            required-capabilities skills resolved-skills tools
            tools-specified-p disabled-tools approval-mode max-steps
            context-budget subagent-limit background source path digest
            provenance diagnostics resolved-p)))
  "One declared or resolved agent profile."
  id revision extends instructions provider model
  required-capabilities skills resolved-skills tools tools-specified-p
  disabled-tools approval-mode max-steps context-budget subagent-limit
  background source path digest provenance diagnostics resolved-p)

(cl-defstruct (che-agent-profile--candidate
               (:constructor che-agent-profile--candidate-create))
  id path scope priority)

(defvar che-agent-profile--registry (make-hash-table :test 'eq)
  "Explicit agent profile declarations keyed by id.")

(defvar che-agent-profile--candidates (make-hash-table :test 'eq)
  "Discovered agent profile candidates keyed by id.")

(defvar che-agent-profile--discovery-root nil
  "Canonical project root used for the current profile index.")

(defvar che-agent-profile--discovered-p nil
  "Whether profile candidates have been indexed at least once.")

(defvar che-agent-profile-tool-advertisement-functions nil
  "Functions that may narrow the tools advertised for one agent run.

Each function receives SESSION, the resolved PROFILE, and the authorized tool
list.  The first non-nil return value must be a plist containing
`:advertised-tools'.  Advertisement may only narrow authority; it never grants
a tool that the resolved profile or session disabled.")

(defun che-agent-profile--validate (profile)
  "Validate and return declared PROFILE."
  (unless (che-agent-profile-p profile)
    (error "Not an agent profile: %S" profile))
  (let ((approval (che-agent-profile-approval-mode profile)))
    (unless (symbolp (che-agent-profile-id profile))
      (error "Agent profile id must be a symbol"))
    (unless (and (stringp (che-agent-profile-revision profile))
                 (not (string-empty-p (che-agent-profile-revision profile))))
      (error "Agent profile revision must be nonempty text"))
    (unless (seq-every-p
             #'symbolp
             (append (che-agent-profile-extends profile)
                     (che-agent-profile-skills profile)
                     (che-agent-profile-tools profile)
                     (che-agent-profile-disabled-tools profile)))
      (error "Agent profile references must be symbols: %s"
             (che-agent-profile-id profile)))
    (unless (or (null (che-agent-profile-instructions profile))
                (stringp (che-agent-profile-instructions profile)))
      (error "Agent profile instructions must be text"))
    (unless (or (null (che-agent-profile-provider profile))
                (symbolp (che-agent-profile-provider profile)))
      (error "Agent profile provider must be a symbol"))
    (unless (or (null (che-agent-profile-model profile))
                (stringp (che-agent-profile-model profile)))
      (error "Agent profile model must be text"))
    (when (and approval
               (null (che-agent-profile--approval-rank approval)))
      (error "Unknown agent profile approval mode: %S" approval))
    (dolist (value (list (che-agent-profile-max-steps profile)
                         (che-agent-profile-context-budget profile)
                         (che-agent-profile-subagent-limit profile)))
      (unless (or (null value) (and (integerp value) (> value 0)))
        (error "Agent profile limits must be positive integers"))))
  profile)

(defun che-agent-profile--symbol (value field &optional allow-nil)
  "Return VALUE as a symbol suitable for FIELD.
When ALLOW-NIL is non-nil, nil is accepted."
  (cond ((and allow-nil (null value)) nil)
        ((symbolp value) value)
        ((and (stringp value) (not (string-empty-p value))) (intern value))
        (t (error "Agent profile %s must name a symbol: %S" field value))))

(defun che-agent-profile--symbol-list (value field)
  "Return VALUE as a list of symbols for FIELD."
  (cond ((null value) nil)
        ((vectorp value)
         (che-agent-profile--symbol-list (append value nil) field))
        ((listp value)
         (mapcar (lambda (item)
                   (che-agent-profile--symbol item field))
                 value))
        (t (error "Agent profile %s must be an array" field))))

(defun che-agent-profile--manifest-id (path)
  "Return the profile id encoded by manifest PATH."
  (intern (string-remove-suffix
           ".agent.json" (file-name-nondirectory path))))

(defun che-agent-profile--candidate-less-p (left right)
  "Return non-nil when candidate LEFT has lower precedence than RIGHT."
  (let ((lp (che-agent-profile--candidate-priority left))
        (rp (che-agent-profile--candidate-priority right)))
    (if (= lp rp)
        (string< (che-agent-profile--candidate-path left)
                 (che-agent-profile--candidate-path right))
      (< lp rp))))

(defun che-agent-profile--index-directory (directory scope priority)
  "Index profile manifests under DIRECTORY with SCOPE and PRIORITY."
  (when (file-directory-p directory)
    (dolist (path (directory-files directory t "\\.agent\\.json\\'" t))
      (let* ((id (che-agent-profile--manifest-id path))
             (candidate
              (che-agent-profile--candidate-create
               :id id :path path :scope scope :priority priority)))
        (puthash id
                 (cons candidate
                       (gethash id che-agent-profile--candidates))
                 che-agent-profile--candidates)))))

(defun che-agent-profile-discover (&optional project-root)
  "Refresh profile manifest metadata for optional PROJECT-ROOT."
  (clrhash che-agent-profile--candidates)
  (setq che-agent-profile--discovery-root
        (and project-root
             (che-extension--canonical-directory project-root)))
  (setq che-agent-profile--discovered-p t)
  (che-agent-profile--index-directory
   che-agent-profile-user-directory 'user 10)
  (cl-loop for directory in che-agent-profile-additional-directories
           for priority from 20
           do (che-agent-profile--index-directory
               directory 'additional priority))
  (when (and project-root
             (che-extension-project-trusted-p project-root))
    (che-agent-profile--index-directory
     (expand-file-name che-agent-profile-project-directory-name project-root)
     'project 100))
  che-agent-profile--candidates)

(defun che-agent-profile-register (profile)
  "Register explicit PROFILE and return it."
  (che-agent-profile--validate profile)
  (puthash (che-agent-profile-id profile) profile
           che-agent-profile--registry)
  profile)

(defun che-agent-profile-unregister (id)
  "Remove explicit profile ID and return the old declaration."
  (prog1 (gethash id che-agent-profile--registry)
    (remhash id che-agent-profile--registry)))

(defun che-agent-profile-list (&optional project-root)
  "Return profile ids visible for optional PROJECT-ROOT without resolving them."
  (che-agent-profile-discover project-root)
  (let (ids)
    (maphash (lambda (id _profile) (cl-pushnew id ids))
             che-agent-profile--registry)
    (maphash (lambda (id _candidates) (cl-pushnew id ids))
             che-agent-profile--candidates)
    (sort ids (lambda (left right)
                (string< (symbol-name left) (symbol-name right))))))

(defun che-agent-profile--configuration-source (session)
  "Return the owned preparation head for a durable profile mutation."
  (if (not che-session-auto-save) session
    (let ((predecessor (che-session--owned-predecessor (che-session-storage session))))
      (if predecessor
          (plist-get (che-session-store-candidate-sealed predecessor) :session)
        session))))

(defun che-agent-profile--commit-config (session config result)
  "Publish CONFIG, or update an explicitly nonpersistent private Session.
Durable mutations return their actual storage handle rather than early success."
  (if che-session-auto-save
      (che-session-set-tool-config-async session config)
    (che-session-set-tool-config session config)
    result))

;;;###autoload
(defun che-agent-profile-select (profile &optional session project-root)
  "Select PROFILE for SESSION, resolving it against PROJECT-ROOT first.
Return its storage handle when persistent; the profile changes only after ACK."
  (interactive
   (let* ((session (and (boundp 'che--current-session)
                        che--current-session))
          (root default-directory)
          (choices (mapcar #'symbol-name
                           (che-agent-profile-list root))))
     (list (intern (completing-read "Agent profile: " choices nil t))
           session root)))
  (let ((session (or session
                     (and (boundp 'che--current-session)
                          che--current-session))))
    (unless session
      (error "No current chat session"))
    (che-agent-profile-resolve profile (or project-root default-directory))
    (let ((config (che-session-store--copy-detached
                   (che-session-tool-config
                    (che-agent-profile--configuration-source session)))))
      (che-agent-profile--commit-config
       session (plist-put config :profile profile) profile))))

;;;###autoload
(defun che-agent-profile-clear (&optional session)
  "Clear the selected agent profile from SESSION after durable ACK.
Return its storage handle when persistent, or t for a private Session."
  (interactive)
  (let ((session (or session
                     (and (boundp 'che--current-session)
                          che--current-session))))
    (unless session
      (error "No current chat session"))
    (let (clean)
      (cl-loop for (key value) on (che-session-tool-config
                                    (che-agent-profile--configuration-source session)) by #'cddr
               unless (eq key :profile)
               do (setq clean (append clean (list key value))))
      (che-agent-profile--commit-config session clean t))))

(defun che-agent-profile--read-file (candidate)
  "Parse and validate profile CANDIDATE."
  (let* ((path (che-agent-profile--candidate-path candidate))
         (attributes (file-attributes path))
         (size (and attributes (file-attribute-size attributes))))
    (unless (and size (<= size che-agent-profile-manifest-max-bytes))
      (error "Agent profile manifest is too large: %s" path))
    (with-temp-buffer
      (insert-file-contents path)
      (let* ((text (buffer-string))
             (object (let ((json-object-type 'alist)
                           (json-array-type 'list)
                           (json-key-type 'string)
                           (json-null nil)
                           (json-false :json-false))
                       (json-read-from-string text)))
             (id (che-agent-profile--symbol
                  (che-skill--json-get object 'id) "id"))
             (instructions
              (or (che-skill--json-get object 'instructions) ""))
             (tools-value (che-skill--json-get object 'tools)))
        (unless (che-skill--json-object-fields-p
                 object che-agent-profile-manifest-fields
                 che-agent-profile-manifest-required-fields)
          (error "Agent profile manifest has invalid fields: %s" path))
        (unless (eq id (che-agent-profile--candidate-id candidate))
          (error "Agent profile id %s does not match manifest name %s"
                 id path))
        (unless (stringp instructions)
          (error "Agent profile instructions must be text: %s" path))
        (che-agent-profile--validate
         (che-agent-profile-create
          :id id
         :revision (che-skill--json-get object 'revision)
         :extends (che-agent-profile--symbol-list
                   (che-skill--json-get object 'extends) "extends")
         :instructions instructions
         :provider (che-agent-profile--symbol
                    (che-skill--json-get object 'provider)
                    "provider" t)
         :model (che-skill--json-get object 'model)
         :required-capabilities
         (che-skill--requirements
          (or (che-skill--json-get object 'capabilityRequirements) nil))
         :skills (che-agent-profile--symbol-list
                  (che-skill--json-get object 'skills) "skills")
         :tools (che-agent-profile--symbol-list tools-value "tools")
         :tools-specified-p
         (or tools-value (assoc "tools" object))
         :disabled-tools
         (che-agent-profile--symbol-list
          (che-skill--json-get object 'disabledTools) "disabledTools")
         :approval-mode
         (che-agent-profile--symbol
          (che-skill--json-get object 'approvalMode) "approvalMode" t)
         :max-steps (che-skill--json-get object 'maxSteps)
         :context-budget (che-skill--json-get object 'contextBudget)
         :subagent-limit (che-skill--json-get object 'subagentLimit)
         :background (che-skill--false-to-nil
                      (che-skill--json-get object 'background))
          :source (che-agent-profile--candidate-scope candidate)
          :path path
          :digest (secure-hash 'sha256 text)))))))

(defun che-agent-profile--registered-priority (profile)
  "Return precedence for explicitly registered PROFILE."
  (if (eq (che-agent-profile-source profile) 'builtin) 0 1000))

(defun che-agent-profile--declaration (id project-root)
  "Return the highest-precedence declaration for ID at PROJECT-ROOT."
  (unless (and che-agent-profile--discovered-p
               (equal che-agent-profile--discovery-root
                      (and project-root
                           (che-extension--canonical-directory
                            project-root))))
    (che-agent-profile-discover project-root))
  (unless (or (gethash id che-agent-profile--registry)
              (gethash id che-agent-profile--candidates))
    (che-agent-profile-discover project-root))
  (let* ((registered (gethash id che-agent-profile--registry))
         (candidates (gethash id che-agent-profile--candidates))
         (candidate (and candidates
                         (car (last
                               (sort (copy-sequence candidates)
                                     #'che-agent-profile--candidate-less-p)))))
         (candidate-priority
          (and candidate (che-agent-profile--candidate-priority candidate))))
    (cond
     ((and registered
           (or (null candidate)
               (>= (che-agent-profile--registered-priority registered)
                   candidate-priority)))
      registered)
     (candidate (che-agent-profile--read-file candidate))
     (t (error "Unknown agent profile: %s" id)))))

(defun che-agent-profile--ordered-union (left right)
  "Return ordered union of LEFT followed by new members from RIGHT."
  (let ((result (copy-sequence left)))
    (dolist (item right result)
      (unless (memq item result)
        (setq result (append result (list item)))))))

(defun che-agent-profile--intersection (left right)
  "Return ordered intersection of LEFT and RIGHT."
  (seq-filter (lambda (item) (memq item right)) left))

(defun che-agent-profile--merge-requirements (left right)
  "Merge capability requirement plists LEFT and RIGHT conservatively."
  (let ((result (copy-tree left)))
    (cl-loop for (key value) on right by #'cddr
             do (let ((old (plist-get result key)))
                  (setq result
                        (plist-put
                         result key
                         (cond
                          ((null old) value)
                          ((equal old value) old)
                          ((and (numberp old) (numberp value))
                           (max old value))
                          ((and (listp old) (listp value))
                           (delete-dups (append old value)))
                          ((or (eq old t) (eq value t)) t)
                          (t
                           (error "Conflicting capability requirement %s"
                                  key)))))))
    result))

(defun che-agent-profile--approval-rank (mode)
  "Return strictness rank for approval MODE."
  (pcase (che-approval-normalize-mode mode)
    ('dangerous 0)
    ('guarded 1)
    ('manual 2)
    (_ nil)))

(defun che-agent-profile--stricter-approval (left right)
  "Return the stricter approval mode of LEFT and RIGHT."
  (cond ((null left) right)
        ((null right) left)
        ((>= (che-agent-profile--approval-rank left)
             (che-agent-profile--approval-rank right)) left)
        (t right)))

(defun che-agent-profile--min-present (left right)
  "Return the smaller non-nil value from LEFT and RIGHT."
  (cond ((null left) right)
        ((null right) left)
        (t (min left right))))

(defun che-agent-profile--plist-delete (plist key)
  "Return PLIST without KEY and its value."
  (let (result)
    (cl-loop for (item value) on plist by #'cddr
             unless (eq item key)
             do (setq result (append result (list item value))))
    result))

(defun che-agent-profile--merge (base addition)
  "Merge resolved BASE with declaration ADDITION."
  (let* ((result (copy-che-agent-profile base))
         (provider-changed-p
          (and (che-agent-profile-provider result)
               (che-agent-profile-provider addition)
               (not (eq (che-agent-profile-provider result)
                        (che-agent-profile-provider addition)))))
        diagnostics
        (addition-instructions
         (let ((value (che-agent-profile-instructions addition)))
           (cond ((and (stringp value) (not (string-blank-p value)))
                  (list value))
                 ((listp value) value)
                 (t nil)))))
    (when provider-changed-p
      (push (format "provider overridden by %s"
                    (che-agent-profile-id addition)) diagnostics))
    (when (and (che-agent-profile-model result)
               (che-agent-profile-model addition)
               (not (equal (che-agent-profile-model result)
                           (che-agent-profile-model addition))))
      (push (format "model overridden by %s"
                    (che-agent-profile-id addition)) diagnostics))
    (setf
     (che-agent-profile-instructions result)
     (delq nil
           (append (che-agent-profile-instructions result)
                   addition-instructions))
     (che-agent-profile-provider result)
     (or (che-agent-profile-provider addition)
         (che-agent-profile-provider result))
     (che-agent-profile-model result)
     (or (che-agent-profile-model addition)
         (and (not provider-changed-p)
              (che-agent-profile-model result)))
     (che-agent-profile-required-capabilities result)
     (che-agent-profile--merge-requirements
      (che-agent-profile-required-capabilities result)
      (che-agent-profile-required-capabilities addition))
     (che-agent-profile-skills result)
     (che-agent-profile--ordered-union
      (che-agent-profile-skills result)
      (che-agent-profile-skills addition))
     (che-agent-profile-disabled-tools result)
     (che-agent-profile--ordered-union
      (che-agent-profile-disabled-tools result)
      (che-agent-profile-disabled-tools addition))
     (che-agent-profile-approval-mode result)
     (che-agent-profile--stricter-approval
      (che-agent-profile-approval-mode result)
      (che-agent-profile-approval-mode addition))
     (che-agent-profile-max-steps result)
     (che-agent-profile--min-present
      (che-agent-profile-max-steps result)
      (che-agent-profile-max-steps addition))
     (che-agent-profile-context-budget result)
     (che-agent-profile--min-present
      (che-agent-profile-context-budget result)
      (che-agent-profile-context-budget addition))
     (che-agent-profile-subagent-limit result)
     (che-agent-profile--min-present
      (che-agent-profile-subagent-limit result)
      (che-agent-profile-subagent-limit addition))
     (che-agent-profile-background result)
     (and (che-agent-profile-background result)
          (che-agent-profile-background addition))
     (che-agent-profile-provenance result)
     (append
      (che-agent-profile-provenance result)
      (or (and (che-agent-profile-resolved-p addition)
               (che-agent-profile-provenance addition))
          (list (list :id (che-agent-profile-id addition)
                      :revision (che-agent-profile-revision addition)
                      :source (che-agent-profile-source addition)
                      :path (che-agent-profile-path addition)
                      :digest (che-agent-profile-digest addition)))))
     (che-agent-profile-diagnostics result)
     (append (che-agent-profile-diagnostics result)
             (nreverse diagnostics)))
    (when (che-agent-profile-tools-specified-p addition)
      (if (che-agent-profile-tools-specified-p result)
          (setf (che-agent-profile-tools result)
                (che-agent-profile--intersection
                 (che-agent-profile-tools result)
                 (che-agent-profile-tools addition)))
        (setf (che-agent-profile-tools result)
              (copy-sequence (che-agent-profile-tools addition))
              (che-agent-profile-tools-specified-p result) t)))
    result))

(defun che-agent-profile--resolve-declaration (id project-root stack)
  "Resolve profile ID for PROJECT-ROOT while tracking inheritance STACK."
  (when (memq id stack)
    (signal 'che-agent-profile-cycle
            (list (reverse (cons id stack)))))
  (let* ((declaration (che-agent-profile--declaration id project-root))
         (resolved (che-agent-profile-create
                    :id id :revision (che-agent-profile-revision declaration)
                    :instructions nil :source (che-agent-profile-source declaration)
                    :background t :resolved-p t)))
    (dolist (parent (che-agent-profile-extends declaration))
      (setq resolved
            (che-agent-profile--merge
             resolved
             (che-agent-profile--resolve-declaration
              parent project-root (cons id stack)))))
    (setq resolved (che-agent-profile--merge resolved declaration))
    (setf (che-agent-profile-id resolved) id
          (che-agent-profile-revision resolved)
          (che-agent-profile-revision declaration)
          (che-agent-profile-source resolved)
          (che-agent-profile-source declaration)
          (che-agent-profile-path resolved)
          (che-agent-profile-path declaration)
          (che-agent-profile-resolved-p resolved) t)
    resolved))

(defun che-agent-profile--capability-satisfies-p (actual required)
  "Return non-nil when ACTUAL satisfies REQUIRED."
  (cond
   ((eq required t) (eq actual t))
   ((numberp required)
    (and (numberp actual) (>= actual required)))
   ((listp required)
    (and (listp actual)
         (seq-every-p
          (lambda (item)
            (seq-some (lambda (available)
                        (equal (format "%s" available) (format "%s" item)))
                      actual))
          required)))
   (t (equal actual required))))

(defun che-agent-profile--validate-capabilities
    (provider model requirements profile-id)
  "Require PROVIDER MODEL to satisfy REQUIREMENTS for PROFILE-ID."
  (let ((capabilities (che-model-capabilities-resolve provider model)))
    (cl-loop for (key required) on requirements by #'cddr
             for actual = (che-model-capability capabilities key)
             unless (che-agent-profile--capability-satisfies-p
                     actual required)
             do (signal
                 'che-agent-profile-capability-mismatch
                 (list profile-id key required actual provider model)))))

(defun che-agent-profile--effective-tool-config (session profile)
  "Return conservative tool config combining SESSION and PROFILE."
  (let* ((session-config (and session (che-session-tool-config session)))
         (session-enabled (plist-get session-config :enabled-tools))
         (session-enabled-specified-p
          (and session-config (plist-member session-config :enabled-tools)))
         (session-disabled (plist-get session-config :disabled-tools))
         (profile-enabled
          (and (che-agent-profile-tools-specified-p profile)
               (che-agent-profile-tools profile)))
         (enabled
          (cond
           ((and session-enabled-specified-p
                 (che-agent-profile-tools-specified-p profile))
            (che-agent-profile--intersection
             session-enabled profile-enabled))
           (session-enabled-specified-p (copy-sequence session-enabled))
           ((che-agent-profile-tools-specified-p profile)
            (copy-sequence profile-enabled))
           (t nil)))
         (disabled
          (che-agent-profile--ordered-union
           session-disabled (che-agent-profile-disabled-tools profile)))
         (config (copy-tree session-config)))
    (setq config (plist-put config :profile (che-agent-profile-id profile)))
    (when (che-agent-profile-subagent-limit profile)
      (setq config
            (plist-put config :subagent-max-depth
                       (che-agent-profile-subagent-limit profile))))
    (if enabled
        (setq config (plist-put config :enabled-tools enabled))
      (when (or session-enabled-specified-p
                (che-agent-profile-tools-specified-p profile))
        (setq config (plist-put config :enabled-tools nil))))
    (if disabled
        (setq config (plist-put config :disabled-tools disabled))
      (setq config (plist-put config :disabled-tools nil)))
    (when-let ((selection
                (run-hook-with-args-until-success
                 'che-agent-profile-tool-advertisement-functions
                 session profile enabled)))
      (let ((advertised (plist-get selection :advertised-tools)))
        (unless (and (plist-member selection :advertised-tools)
                     (seq-every-p
                      (lambda (tool)
                        (and (memq tool enabled)
                             (not (memq tool disabled))))
                      advertised))
          (signal 'che-agent-profile-authority-expansion
                  (list (che-agent-profile-id profile)
                        'advertised-tools advertised)))
        (setq config (plist-put config :advertised-tools advertised))))
    config))

(defun che-agent-profile--tool-authorized-p (tool config)
  "Return non-nil when TOOL is permitted by effective CONFIG."
  (let ((enabled (plist-get config :enabled-tools))
        (disabled (plist-get config :disabled-tools)))
    (and (or (not (plist-member config :enabled-tools))
             (memq tool enabled))
         (not (memq tool disabled)))))

(defun che-agent-profile--validate-skill-tools (skills tool-config profile-id)
  "Ensure SKILLS do not widen TOOL-CONFIG for PROFILE-ID."
  (dolist (skill skills)
    (dolist (tool (che-skill-tools skill))
      (unless (che-agent-profile--tool-authorized-p tool tool-config)
        (signal 'che-agent-profile-authority-expansion
                (list profile-id (che-skill-id skill) tool))))))

(defun che-agent-profile--digest (profile)
  "Return a deterministic digest of resolved PROFILE."
  (secure-hash
   'sha256
   (prin1-to-string
    (list (che-agent-profile-id profile)
          (che-agent-profile-revision profile)
          (che-agent-profile-provider profile)
          (che-agent-profile-model profile)
          (che-agent-profile-required-capabilities profile)
          (che-agent-profile-skills profile)
          (che-agent-profile-tools profile)
          (che-agent-profile-tools-specified-p profile)
          (che-agent-profile-disabled-tools profile)
          (che-agent-profile-approval-mode profile)
          (che-agent-profile-max-steps profile)
          (che-agent-profile-context-budget profile)
          (che-agent-profile-subagent-limit profile)
          (che-agent-profile-background profile)
          (secure-hash 'sha256
                       (or (che-agent-profile-instructions profile) ""))
          (mapcar
           (lambda (skill)
             (list (che-skill-id skill)
                   (che-skill-revision skill)
                   (che-skill-source skill)
                   (che-skill-digest skill)
                   (secure-hash 'sha256
                                (or (che-skill-instructions skill) ""))
                   (che-skill-tools skill)
                   (che-skill-capability-requirements skill)))
           (che-agent-profile-resolved-skills profile))
          (che-agent-profile-provenance profile)))))

(defun che-agent-profile-resolve (id &optional project-root)
  "Resolve agent profile ID for optional PROJECT-ROOT."
  (let* ((id (che-agent-profile--symbol id "id"))
         (profile (che-agent-profile--resolve-declaration
                   id project-root nil))
         (skills (mapcar (lambda (skill-id)
                           (che-skill-resolve skill-id project-root))
                         (che-agent-profile-skills profile)))
         (instructions
          (append
           (che-agent-profile-instructions profile)
           (delq nil
                 (mapcar (lambda (skill)
                           (let ((text (che-skill-instructions skill)))
                             (and (not (string-blank-p text)) text)))
                         skills))))
         (requirements (che-agent-profile-required-capabilities profile)))
    (dolist (skill skills)
      (setq requirements
            (che-agent-profile--merge-requirements
             requirements (che-skill-capability-requirements skill))))
    (let ((merged (string-join instructions "\n\n")))
      (when (> (length merged) che-agent-profile-instructions-max-chars)
        (error "Resolved instructions exceed the profile limit: %s" id))
      (setf (che-agent-profile-instructions profile) merged))
    (setf (che-agent-profile-resolved-skills profile) skills
          (che-agent-profile-required-capabilities profile) requirements)
    (setf (che-agent-profile-digest profile)
          (che-agent-profile--digest profile))
    profile))

(defun che-agent-profile--execution-session
    (session tool-config approval-mode)
  "Return a transient SESSION copy with TOOL-CONFIG and APPROVAL-MODE."
  (let ((execution (if session
                       (copy-che-session session)
                     (make-che-session))))
    (setf (che-session-tool-config execution) tool-config
          (che-session-approval-mode execution) approval-mode)
    execution))

(defun che-agent-profile-restrict-config (config)
  "Narrow prepared CONFIG by its caller's per-run `:disabled-tools'.

Keep canonical Session policy unchanged.  The execution Session carries the
restrictions through the existing capability snapshot and execution gate."
  (let ((disabled (plist-get config :disabled-tools)))
    (unless (and (proper-list-p disabled)
                 (seq-every-p (lambda (id)
                                (and id (symbolp id) (not (keywordp id))))
                              disabled))
      (error "Per-run disabled tools must be a list of tool symbols"))
    (if (null disabled)
        config
      (let* ((owner (or (plist-get config :execution-session)
                        (plist-get config :session)))
             (execution (if owner (copy-che-session owner)
                          (make-che-session)))
             (policy (copy-tree (and owner (che-session-tool-config owner))))
             (excluded (che-agent-profile--ordered-union
                        (plist-get policy :disabled-tools) disabled)))
        (setq policy (plist-put policy :disabled-tools excluded))
        (when (plist-member policy :advertised-tools)
          (setq policy
                (plist-put policy :advertised-tools
                           (seq-remove (lambda (id) (memq id excluded))
                                       (plist-get policy :advertised-tools)))))
        (setf (che-session-tool-config execution) policy)
        (plist-put (copy-sequence config) :execution-session execution)))))

(defun che-agent-profile-prepare-config (config)
  "Resolve the selected profile in CONFIG and return prepared run config.

The original session and its message history are never mutated."
  (let* ((session (plist-get config :session))
         (session-profile
          (and session
               (plist-get (che-session-tool-config session) :profile)))
         (selected (or (plist-get config :profile) session-profile
                       (and session
                            (che-session-metadata-get session 'code-enabled)
                            'code))))
    (if (null selected)
        config
      (when (and (eq selected 'code)
                 (not (gethash 'code che-agent-profile--registry)))
        (require 'che-capability-packs))
      (let* ((project-root (or (plist-get config :project-root)
                               default-directory))
             (profile (che-agent-profile-resolve selected project-root))
             (base-provider (plist-get config :provider))
             (base-model (plist-get config :model))
             (provider (or (che-agent-profile-provider profile)
                           base-provider))
             (request-options (copy-tree
                               (or (plist-get config :request-options) nil)))
             (model (or (che-agent-profile-model profile)
                        (and (eq provider base-provider)
                             base-model)
                        (plist-get (che-llm-get-provider-config provider)
                                   :model)))
             (tool-config
              (let ((preview (and session (copy-che-session session))))
                (when (and preview (plist-get config :task-id))
                  ;; Only the preview changes; admission has not published a Task.
                  (setf (che-session-metadata preview)
                        (cons (cons 'activeTaskId (plist-get config :task-id))
                              (assq-delete-all 'activeTaskId
                                               (copy-tree (che-session-metadata session))))))
                (che-agent-profile--effective-tool-config preview profile)))
             (base-approval (che-approval-effective-mode session))
             (profile-approval (che-agent-profile-approval-mode profile))
             (effective-approval
              (che-agent-profile--stricter-approval
               base-approval profile-approval))
             (messages (copy-sequence (plist-get config :messages)))
             (instructions (che-agent-profile-instructions profile))
             (caller-max (plist-get config :max-steps))
             (profile-max (che-agent-profile-max-steps profile)))
        (unless provider
          (error "Agent profile %s did not resolve a provider" selected))
        (when (che-agent-profile-required-capabilities profile)
          (che-agent-profile--validate-capabilities
           provider model
           (che-agent-profile-required-capabilities profile)
           (che-agent-profile-id profile)))
        (che-agent-profile--validate-skill-tools
         (che-agent-profile-resolved-skills profile)
         tool-config (che-agent-profile-id profile))
        (when (and profile-approval
                   (< (che-agent-profile--approval-rank profile-approval)
                      (che-agent-profile--approval-rank base-approval)))
          (setf (che-agent-profile-diagnostics profile)
                (append
                 (che-agent-profile-diagnostics profile)
                 (list (format "approval mode %s could not weaken %s"
                               profile-approval base-approval)))))
        (when (and (stringp instructions)
                   (not (string-blank-p instructions)))
          (setq messages
                (cons
                 (make-che-message
                  :id (che-session-new-message-id "agent-profile")
                  :role :system
                  :content instructions
                  :timestamp (current-time)
                  :metadata
                  (list :runtime-profile (che-agent-profile-id profile)
                        :revision (che-agent-profile-revision profile)))
                 messages)))
        (let ((prepared (copy-tree config)))
          (setq prepared (plist-put prepared :provider provider))
          (setq prepared (plist-put prepared :model model))
          (setq prepared (plist-put prepared :messages messages))
          (setq prepared (plist-put prepared :request-options request-options))
          (setq prepared (plist-put prepared :profile-resolved profile))
          (setq prepared
                (plist-put
                 prepared :execution-session
                 (che-agent-profile--execution-session
                  session tool-config effective-approval)))
          (when (or caller-max profile-max)
            (setq prepared
                  (plist-put prepared :max-steps
                             (che-agent-profile--min-present
                              caller-max profile-max))))
          prepared)))))

(defun che-agent-profile--audit-tool-names (tools)
  "Return bounded string ids for TOOLS."
  (mapcar #'symbol-name
          (seq-take (or tools nil) che-agent-profile-audit-tool-limit)))

(defun che-agent-profile-snapshot (profile &optional execution-session)
  "Return bounded audit facts for resolved PROFILE.
When EXECUTION-SESSION is non-nil, include the actual effective authority."
  (when (che-agent-profile-p profile)
    (let* ((tool-config (and execution-session
                             (che-session-tool-config execution-session)))
           (enabled-specified-p
            (and tool-config (plist-member tool-config :enabled-tools)))
           (enabled (plist-get tool-config :enabled-tools))
           (disabled (plist-get tool-config :disabled-tools))
           (effective-approval
            (and execution-session
                 (che-session-approval-mode execution-session))))
      (list
       (cons 'profile_id (symbol-name (che-agent-profile-id profile)))
       (cons 'revision (che-agent-profile-revision profile))
       (cons 'source (format "%s" (che-agent-profile-source profile)))
       (cons 'digest (che-agent-profile-digest profile))
       (cons 'provider (and (che-agent-profile-provider profile)
                            (symbol-name
                             (che-agent-profile-provider profile))))
       (cons 'model (che-agent-profile-model profile))
       (cons 'skills
             (mapcar
              (lambda (skill)
                (list
                 (cons 'id (symbol-name (che-skill-id skill)))
                 (cons 'revision (che-skill-revision skill))
                 (cons 'source (format "%s" (che-skill-source skill)))
                 (cons 'digest (che-skill-digest skill))))
              (che-agent-profile-resolved-skills profile)))
       (cons 'tool_count
             (and (che-agent-profile-tools-specified-p profile)
                  (length (che-agent-profile-tools profile))))
       (cons 'enabled_tools_specified
             (and enabled-specified-p t))
       (cons 'enabled_tools
             (and enabled-specified-p
                  (che-agent-profile--audit-tool-names enabled)))
       (cons 'enabled_tools_truncated
             (and enabled-specified-p
                  (> (length enabled) che-agent-profile-audit-tool-limit)))
       (cons 'disabled_tools
             (che-agent-profile--audit-tool-names disabled))
       (cons 'disabled_tools_truncated
             (> (length disabled) che-agent-profile-audit-tool-limit))
       (cons 'approval_mode
             (and (che-agent-profile-approval-mode profile)
                  (symbol-name
                   (che-agent-profile-approval-mode profile))))
       (cons 'effective_approval_mode
             (and effective-approval (symbol-name effective-approval)))
       (cons 'max_steps (che-agent-profile-max-steps profile))
       (cons 'context_budget (che-agent-profile-context-budget profile))
       (cons 'subagent_max_depth
             (che-agent-profile-subagent-limit profile))
       (cons 'background (and (che-agent-profile-background profile) t))
       (cons 'diagnostics (che-agent-profile-diagnostics profile))))))

(provide 'che-agent-profile)
;;; che-agent-profile.el ends here
