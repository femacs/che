;;; chat-model-capabilities.el --- Model capability facts -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; Author: chat.el contributors
;; Keywords: llm, runtime, capabilities

;;; Commentary:

;; Model behavior is data here, not a branch on a model name.  Static
;; registration is the offline floor, discovery may refresh it, and an
;; explicit user declaration outranks both.  Unknown is a real value: it
;; never silently becomes either supported or unsupported.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'chat-content)

(declare-function chat-llm-get-provider-config "chat-llm" (provider))
(declare-function chat-message-parts "chat-session" (message))

(defgroup chat-model-capabilities nil
  "Model capability declarations and discovery cache."
  :group 'chat-llm)

(defcustom chat-model-discovery-cache-file
  (expand-file-name "model-discovery.json" (expand-file-name "~/.chat/"))
  "Cache of dynamically discovered model capability facts."
  :type 'file
  :group 'chat-model-capabilities)

(defcustom chat-model-discovery-cache-ttl 86400
  "Default lifetime in seconds for dynamically discovered model facts."
  :type 'integer
  :group 'chat-model-capabilities)

(defcustom chat-model-default-context-window 262144
  "Default selected context window in tokens.

This is a request budget, not a claim about model capability.  The selected
provider/model must declare an exact maximum at least this large or request
preflight fails.  Provider config or request option `:context-window' may
select a different positive integer, which leaves room for 1M and future
larger windows without adding size-specific branches."
  :type '(integer :tag "Tokens")
  :group 'chat-model-capabilities)

(defcustom chat-model-default-reasoning-effort 'high
  "Default reasoning effort for models with an exact effort vocabulary.

The default deliberately cannot be `max'.  `max' remains available as an
explicit request choice when the selected model declares it."
  :type '(choice (const none) (const minimal) (const low) (const medium)
                 (const high) (const xhigh) (const ultra))
  :group 'chat-model-capabilities)

(cl-defstruct
    (chat-model-capabilities
     (:constructor
      chat-model-capabilities-create
      (&key
       provider model (source 'unknown) updated-at expires-at
       (stream 'unknown) (tools 'unknown) (tool-choice 'unknown)
       (reasoning 'unknown) (reasoning-replay 'unknown)
       (thinking-options 'unknown) (reasoning-efforts 'unknown)
       (input-modalities 'unknown)
       (structured-output 'unknown) (context-window 'unknown)
       (max-output-tokens 'unknown) (supported-options 'unknown)
       (fixed-options 'unknown) (incompatible-options 'unknown))))
  "Resolved facts for one provider MODEL.

Boolean capabilities use t, nil or `unknown'.  Enumerated, collection and
numeric capabilities also use `unknown' when no declaration is available."
  provider model source updated-at expires-at
  stream tools tool-choice reasoning reasoning-replay thinking-options
  reasoning-efforts input-modalities structured-output context-window
  max-output-tokens supported-options fixed-options incompatible-options)

(defconst chat-model-capabilities--fields
  '(:stream :tools :tool-choice :reasoning :reasoning-replay
    :thinking-options :reasoning-efforts :input-modalities
    :structured-output :context-window :max-output-tokens
    :supported-options :fixed-options :incompatible-options)
  "Capability keys accepted in registration plists.")

(defconst chat-model-capabilities--tuning-options
  '(:temperature :top-p :presence-penalty :frequency-penalty
    :reasoning :reasoning-effort :thinking :max-tokens)
  "Request tuning keys governed by exact model capability facts.")

(defconst chat-model-capabilities--configuration-options
  (append chat-model-capabilities--tuning-options '(:context-window))
  "Model configuration keys recorded in effective request facts.")

(defconst chat-model-capabilities--wire-symbols
  `(("unknown" . unknown)
    ("auto" . auto)
    ("all-assistant" . all-assistant)
    ("tool-calls" . tool-calls)
    ("enabled" . enabled)
    ("disabled" . disabled)
    ("none" . none)
    ("minimal" . minimal)
    ("low" . low)
    ("medium" . medium)
    ("high" . high)
    ("xhigh" . xhigh)
    ("max" . max)
    ("ultra" . ultra)
    ("text" . text)
    ("image" . image)
    ("file" . file)
    ("audio" . audio)
    ("video" . video)
    ("json-object" . json-object)
    ("json-schema" . json-schema)
    ,@(mapcar (lambda (key) (cons (symbol-name key) key))
              chat-model-capabilities--tuning-options))
  "Closed mapping from persisted capability atoms to Lisp symbols.")

(defconst chat-model-capabilities--wire-fields
  (mapcar (lambda (key)
            (cons (substring (symbol-name key) 1) key))
          chat-model-capabilities--fields)
  "Exact persisted field names for model capability facts.")

(defvar chat-model-capabilities--registry nil
  "Capability declarations before source-priority resolution.")

(defvar chat-model-discovery--cache (make-hash-table :test 'eq)
  "Provider symbols to discovery cache entries.")

(defvar chat-model-discovery--loaded nil
  "Whether `chat-model-discovery-cache-file' has been read.")

(defun chat-model-capabilities--source-priority (source)
  "Return merge priority for capability SOURCE."
  (pcase source
    ('fallback 0)
    ('static 10)
    ('discovered 20)
    ('user 30)
    (_ 0)))

(defun chat-model-capabilities--clean-values (values)
  "Return the supported capability entries from plist VALUES."
  (let ((remaining values)
        seen
        clean)
    (while remaining
      (unless (and (keywordp (car remaining)) (cdr remaining))
        (error "Capability facts must be a complete keyword plist: %S" values))
      (let ((key (pop remaining))
            (value (pop remaining)))
        (unless (memq key chat-model-capabilities--fields)
          (error "Unknown model capability: %s" key))
        (when (memq key seen)
          (error "Duplicate model capability: %s" key))
        (push key seen)
        (setq clean (plist-put clean key value))))
    clean))

(defun chat-model-capabilities-register
    (provider model values &optional source updated-at expires-at)
  "Register capability VALUES for PROVIDER and optional MODEL.

SOURCE is `fallback', `static', `discovered' or `user'.  A declaration
with the same provider, model and source replaces the earlier one."
  (unless (symbolp provider)
    (error "Capability provider must be a symbol: %S" provider))
  (unless (or (null model) (stringp model))
    (error "Capability model must be a string or nil: %S" model))
  (let ((source (or source 'static)))
    (setq chat-model-capabilities--registry
          (cons (list :provider provider
                      :model model
                      :source source
                      :updated-at updated-at
                      :expires-at expires-at
                      :values (chat-model-capabilities--clean-values values))
                (seq-remove
                 (lambda (entry)
                   (and (eq provider (plist-get entry :provider))
                        (equal model (plist-get entry :model))
                        (eq source (plist-get entry :source))))
                 chat-model-capabilities--registry)))))

(defun chat-model-capabilities-register-provider (provider config)
  "Register capability facts carried by provider CONFIG for PROVIDER."
  (setq chat-model-capabilities--registry
        (seq-remove
         (lambda (entry)
           (and (eq provider (plist-get entry :provider))
                (memq (plist-get entry :source) '(fallback static))))
         chat-model-capabilities--registry))
  (let* ((source (or (plist-get config :capabilities-source) 'fallback))
         (values (copy-tree (or (plist-get config :capabilities) nil))))
    ;; The two limits a registration may state as provider options rather than
    ;; inside a capability recipe.  Leaving `:context-window' out of the facts
    ;; made a provider declared this way unresolvable: the window was written
    ;; down, and every selection and every request was still refused for a
    ;; window nobody had failed to state.  Both are declarations of the same
    ;; kind as a recipe's, so they carry the registration's source and a
    ;; discovered value still replaces them.
    (dolist (key '(:max-output-tokens :context-window))
      (when (and (plist-get config key)
                 (not (plist-member values key)))
        (setq values (plist-put values key (plist-get config key)))))
    (chat-model-capabilities-register provider nil values source)
    (dolist (entry (plist-get config :model-capabilities))
      (chat-model-capabilities-register
       provider (car entry) (cdr entry) source))))

(defun chat-model-capabilities--entry-less-p (left right)
  "Return non-nil when LEFT should be applied before RIGHT."
  (let ((lp (chat-model-capabilities--source-priority
             (plist-get left :source)))
        (rp (chat-model-capabilities--source-priority
             (plist-get right :source))))
    (if (= lp rp)
        (and (null (plist-get left :model))
             (plist-get right :model))
      (< lp rp))))

(defun chat-model-capabilities--set (capabilities key value)
  "Set KEY on CAPABILITIES to VALUE."
  (pcase key
    (:stream (setf (chat-model-capabilities-stream capabilities) value))
    (:tools (setf (chat-model-capabilities-tools capabilities) value))
    (:tool-choice
     (setf (chat-model-capabilities-tool-choice capabilities) value))
    (:reasoning
     (setf (chat-model-capabilities-reasoning capabilities) value))
    (:reasoning-replay
     (setf (chat-model-capabilities-reasoning-replay capabilities) value))
    (:thinking-options
     (setf (chat-model-capabilities-thinking-options capabilities) value))
    (:reasoning-efforts
     (setf (chat-model-capabilities-reasoning-efforts capabilities) value))
    (:input-modalities
     (setf (chat-model-capabilities-input-modalities capabilities) value))
    (:structured-output
     (setf (chat-model-capabilities-structured-output capabilities) value))
    (:context-window
     (setf (chat-model-capabilities-context-window capabilities) value))
    (:max-output-tokens
     (setf (chat-model-capabilities-max-output-tokens capabilities) value))
    (:supported-options
     (setf (chat-model-capabilities-supported-options capabilities) value))
    (:fixed-options
     (setf (chat-model-capabilities-fixed-options capabilities) value))
    (:incompatible-options
     (setf (chat-model-capabilities-incompatible-options capabilities) value))))

(defun chat-model-capabilities-resolve (provider &optional model)
  "Resolve capability facts for PROVIDER and optional MODEL."
  (chat-model-discovery-load-cache)
  (let* ((entries
          (seq-filter
           (lambda (entry)
             (and (eq provider (plist-get entry :provider))
                  (or (null (plist-get entry :model))
                      (equal model (plist-get entry :model)))))
           chat-model-capabilities--registry))
         (ordered (sort (copy-sequence entries)
                        #'chat-model-capabilities--entry-less-p))
         (resolved (chat-model-capabilities-create
                    :provider provider :model model))
         (sources nil))
    (dolist (entry ordered)
      (let ((values (plist-get entry :values)))
        (dolist (key chat-model-capabilities--fields)
          (when (and (plist-member values key)
                     (not (eq 'unknown (plist-get values key))))
            (chat-model-capabilities--set resolved key (plist-get values key))))
        (when values
          (push (plist-get entry :source) sources)
          (setf (chat-model-capabilities-updated-at resolved)
                (or (plist-get entry :updated-at)
                    (chat-model-capabilities-updated-at resolved)))
          (setf (chat-model-capabilities-expires-at resolved)
                (or (plist-get entry :expires-at)
                    (chat-model-capabilities-expires-at resolved))))))
    (setf (chat-model-capabilities-source resolved)
          (or (car sources) 'unknown))
    resolved))

(defun chat-model-capability (capabilities key)
  "Return capability KEY from CAPABILITIES."
  (pcase key
    (:stream (chat-model-capabilities-stream capabilities))
    (:tools (chat-model-capabilities-tools capabilities))
    (:tool-choice (chat-model-capabilities-tool-choice capabilities))
    (:reasoning (chat-model-capabilities-reasoning capabilities))
    (:reasoning-replay
     (chat-model-capabilities-reasoning-replay capabilities))
    (:thinking-options
     (chat-model-capabilities-thinking-options capabilities))
    (:reasoning-efforts
     (chat-model-capabilities-reasoning-efforts capabilities))
    (:input-modalities (chat-model-capabilities-input-modalities capabilities))
    (:structured-output
     (chat-model-capabilities-structured-output capabilities))
    (:context-window (chat-model-capabilities-context-window capabilities))
    (:max-output-tokens
     (chat-model-capabilities-max-output-tokens capabilities))
    (:supported-options
     (chat-model-capabilities-supported-options capabilities))
    (:fixed-options
     (chat-model-capabilities-fixed-options capabilities))
    (:incompatible-options
     (chat-model-capabilities-incompatible-options capabilities))
    (_ (error "Unknown model capability: %S" key))))

(defun chat-model-capability-supported-p (capabilities key)
  "Return non-nil only when CAPABILITIES explicitly supports KEY."
  (eq t (chat-model-capability capabilities key)))

(defun chat-model-capabilities-message-modalities (messages)
  "Return distinct model input modalities required by MESSAGES."
  (delete-dups
   (apply #'append
          (mapcar
           (lambda (message)
             (mapcar #'chat-content-part-required-modality
                     (chat-message-parts message)))
           messages))))

(defun chat-model-capabilities-validate-messages
    (provider model messages)
  "Validate that PROVIDER MODEL accepts all content in MESSAGES."
  (let* ((capabilities (chat-model-capabilities-resolve provider model))
         (supported (chat-model-capabilities-input-modalities capabilities))
         (required (delq 'text
                         (chat-model-capabilities-message-modalities messages))))
    (dolist (modality required)
      (cond
       ((eq supported 'unknown)
        (error "Input capability is unknown for %s/%s; cannot send %s"
               provider model modality))
       ((not (memq modality supported))
        (error "Model %s/%s does not support %s input"
               provider model modality))))
    capabilities))

(defun chat-model-capabilities--requested-mode (value)
  "Normalize requested capability VALUE to a symbol."
  (cond ((symbolp value) value)
        ((stringp value) (intern value))
        (t value)))

(defun chat-model-capabilities--normalized-option-value (key value)
  "Return VALUE in the comparison form used for tuning option KEY."
  (if (eq key :thinking)
      (cond ((eq value t) 'enabled)
            ((null value) 'disabled)
            (t (chat-model-capabilities--requested-mode value)))
    (chat-model-capabilities--requested-mode value)))

(defun chat-model-capabilities--validate-enumerated-option
    (provider model prepared key vocabulary label)
  "Validate PREPARED KEY against exact VOCABULARY for PROVIDER MODEL.

LABEL names the setting in diagnostics."
  (when (plist-member prepared key)
    (let ((requested
           (chat-model-capabilities--normalized-option-value
            key (plist-get prepared key))))
      (cond
       ((eq vocabulary 'unknown)
        (error "Exact %s values are unknown for model %s on %s"
               label model provider))
       ((null vocabulary)
        (error "Model %s on %s does not support %s"
               model provider label))
       ((not (memq requested vocabulary))
        (error "Model %s on %s does not support %s %s"
               model provider label requested))))))

(defun chat-model-capabilities-effective-context-window
    (provider model &optional options)
  "Return the validated selected context window for PROVIDER MODEL.

OPTIONS `:context-window' overrides provider configuration, which overrides
`chat-model-default-context-window'.  The model's `:context-window'
capability is its exact maximum.  Unknown maxima and oversize selections fail
locally before any provider request is started."
  (let* ((config (chat-llm-get-provider-config provider))
         (selected
          (cond
           ((plist-member options :context-window)
            (plist-get options :context-window))
           ((plist-member config :context-window)
            (plist-get config :context-window))
           (t chat-model-default-context-window)))
         (capabilities (chat-model-capabilities-resolve provider model))
         (maximum (chat-model-capabilities-context-window capabilities)))
    (unless (and (integerp selected) (> selected 0))
      (error "Context window for %s/%s must be a positive integer"
             provider model))
    (unless (and (integerp maximum) (> maximum 0))
      ;; Fail closed, and say what closes the gap: a provider whose window
      ;; nobody declared cannot be requested, and the reader who wants it has
      ;; one place to write it down.
      (error (concat "Exact context-window capability is unknown for %s/%s;"
                     " declare :context-window on the provider registration"
                     " or register a capability recipe")
             provider model))
    (when (> selected maximum)
      (error "Requested context window %d exceeds %s/%s limit %d"
             selected provider model maximum))
    selected))

(defun chat-model-capabilities--inject-default-reasoning-effort
    (provider model prepared vocabulary)
  "Inject the configured non-max effort into PREPARED for PROVIDER MODEL.

VOCABULARY must be exact before a default is injected.  An explicit request
value, including `max', always wins and is validated separately."
  (if (plist-member prepared :reasoning-effort)
      prepared
    (let* ((config (chat-llm-get-provider-config provider))
           (configured-p (plist-member config :reasoning-effort))
           (effort (if configured-p
                       (plist-get config :reasoning-effort)
                     chat-model-default-reasoning-effort)))
      (when (eq (chat-model-capabilities--requested-mode effort) 'max)
        (error "Default reasoning effort must not be max for %s/%s"
               provider model))
      (if (listp vocabulary)
          (plist-put prepared :reasoning-effort effort)
        (if configured-p
            (plist-put prepared :reasoning-effort effort)
          prepared)))))

(defun chat-model-capabilities--apply-fixed-options
    (provider model prepared fixed)
  "Apply exact FIXED options to PREPARED for PROVIDER MODEL.

An explicit conflicting caller value is rejected instead of overwritten."
  (when (and (not (eq fixed 'unknown))
             (not (zerop (% (length fixed) 2))))
    (error "Invalid fixed option declaration for %s/%s" provider model))
  (cl-loop for (key value) on (unless (eq fixed 'unknown) fixed) by #'cddr
           do
           (when (and (plist-member prepared key)
                      (not (equal
                            (chat-model-capabilities--normalized-option-value
                             key (plist-get prepared key))
                            (chat-model-capabilities--normalized-option-value
                             key value))))
             (error "Model %s on %s requires %s to be %S"
                    model provider key value))
           (setq prepared (plist-put prepared key value)))
  prepared)

(defun chat-model-capabilities--reject-incompatible-options
    (provider model prepared rules)
  "Reject exact incompatible option RULES present in PREPARED."
  (dolist (rule (unless (eq rules 'unknown) rules))
    (unless (and (listp rule) (= (length rule) 4)
                 (keywordp (nth 0 rule)) (keywordp (nth 2 rule)))
      (error "Invalid incompatible option declaration for %s/%s"
             provider model))
    (let ((left-key (nth 0 rule))
          (left-value (nth 1 rule))
          (right-key (nth 2 rule))
          (right-value (nth 3 rule)))
      (when (and
             (plist-member prepared left-key)
             (plist-member prepared right-key)
             (equal
              (chat-model-capabilities--normalized-option-value
               left-key (plist-get prepared left-key))
              (chat-model-capabilities--normalized-option-value
               left-key left-value))
             (equal
              (chat-model-capabilities--normalized-option-value
               right-key (plist-get prepared right-key))
              (chat-model-capabilities--normalized-option-value
               right-key right-value)))
        (error "Model %s on %s rejects %s=%S with %s=%S"
               model provider left-key left-value right-key right-value)))))

(defun chat-model-capabilities-prepare-options (provider model options)
  "Validate and normalize request OPTIONS for PROVIDER and MODEL.

Known unsupported or unknown tuning values signal before dispatch.  Exact
fixed values are injected only when the caller did not provide a conflicting
value.  Unknown facts remain visible and never authorize a silent fallback."
  (let* ((capabilities (chat-model-capabilities-resolve provider model))
         (prepared (copy-tree options))
         (stream (chat-model-capabilities-stream capabilities))
         (tools (chat-model-capabilities-tools capabilities))
         (choices (chat-model-capabilities-tool-choice capabilities))
         (structured (chat-model-capabilities-structured-output capabilities))
         (reasoning (chat-model-capabilities-reasoning capabilities))
         (thinking-options
          (chat-model-capabilities-thinking-options capabilities))
         (reasoning-efforts
          (chat-model-capabilities-reasoning-efforts capabilities))
         (modalities (chat-model-capabilities-input-modalities capabilities))
         (max-output (chat-model-capabilities-max-output-tokens capabilities))
         (supported (chat-model-capabilities-supported-options capabilities))
         (fixed (chat-model-capabilities-fixed-options capabilities))
         (incompatible
          (chat-model-capabilities-incompatible-options capabilities)))
    (setq prepared
          (chat-model-capabilities--apply-fixed-options
           provider model prepared fixed))
    (setq prepared
          (chat-model-capabilities--inject-default-reasoning-effort
           provider model prepared reasoning-efforts))
    (setq prepared
          (plist-put prepared :context-window
                     (chat-model-capabilities-effective-context-window
                      provider model prepared)))
    (when (and (plist-get prepared :stream) (null stream))
      (error "Model %s on %s does not support streaming" model provider))
    (when (and (plist-get prepared :tools) (null tools))
      (error "Model %s on %s does not support tools" model provider))
    (when-let* ((choice (plist-get prepared :tool-choice)))
      (let ((choice (chat-model-capabilities--requested-mode choice)))
        (cond
         ((null choices)
          (error "Model %s on %s does not support tool choice" model provider))
         ((and (listp choices) (not (memq choice choices)))
          (error "Model %s on %s does not support tool choice %s"
                 model provider choice)))))
    (when-let* ((format (plist-get prepared :response-format)))
      (let ((mode (chat-model-capabilities--requested-mode format)))
        (cond
         ((null structured)
          (error "Model %s on %s does not support structured output"
                 model provider))
         ((and (listp structured) (not (memq mode structured)))
          (error "Model %s on %s does not support structured output %s"
                 model provider mode)))))
    (when (and (or (and (plist-member prepared :reasoning)
                        (plist-get prepared :reasoning))
                   (plist-member prepared :thinking)
                   (plist-member prepared :reasoning-effort))
               (null reasoning))
      (error "Model %s on %s does not support reasoning" model provider))
    (chat-model-capabilities--validate-enumerated-option
     provider model prepared :thinking thinking-options "thinking mode")
    (chat-model-capabilities--validate-enumerated-option
     provider model prepared :reasoning-effort reasoning-efforts
     "reasoning effort")
    (when-let* ((requested (plist-get prepared :modalities)))
      (when (and (listp modalities)
                 (seq-some (lambda (item) (not (memq item modalities)))
                           requested))
        (error "Model %s on %s does not support requested modalities"
               model provider)))
    (when (plist-member prepared :max-tokens)
      (let ((requested-max (plist-get prepared :max-tokens)))
        (unless (and (integerp requested-max) (> requested-max 0))
          (error "Output token budget for %s/%s must be a positive integer"
                 provider model))
        (when (and (integerp max-output)
                   (> requested-max max-output))
          (error "Requested %d output tokens exceeds %s limit %d"
                 requested-max model max-output))))
    (dolist (key chat-model-capabilities--tuning-options)
      (when (and (plist-member prepared key)
                 (not (and (listp supported) (memq key supported)))
                 (not (and (listp fixed) (plist-member fixed key))))
        (if (eq supported 'unknown)
            (error "Exact support for option %s is unknown for %s/%s"
                   key provider model)
          (error "Model %s on %s does not support option %s"
                 model provider key))))
    (chat-model-capabilities--reject-incompatible-options
     provider model prepared incompatible)
    prepared))

(defun chat-model-capabilities-validate-configuration (provider model)
  "Validate the configured defaults for PROVIDER MODEL and return t.

This runs the same strict preflight used by requests, with no per-request
overrides.  Model-selection UIs use it so an unsupported effort or context
window is rejected while configuring the target, before it can become a
pending Session choice."
  (chat-model-capabilities-prepare-options provider model nil)
  t)

(defun chat-model-capabilities--option-facts (options)
  "Return bounded JSON-safe tuning facts from OPTIONS."
  (let (facts)
    (dolist (key chat-model-capabilities--configuration-options
                 (nreverse facts))
      (when (plist-member options key)
        (push (cons (intern (substring (symbol-name key) 1))
                    (chat-model-capabilities--wire-value
                     (plist-get options key)))
              facts)))))

(defun chat-model-capabilities-effective-facts (provider model options)
  "Return exact public model and effective tuning facts for one request."
  (let* ((capabilities (chat-model-capabilities-resolve provider model))
         (prepared
          (chat-model-capabilities-prepare-options provider model options)))
    `((provider . ,(symbol-name provider))
      (model . ,model)
      (source . ,(symbol-name
                   (chat-model-capabilities-source capabilities)))
      (updatedAt . ,(chat-model-capabilities-updated-at capabilities))
      (expiresAt . ,(chat-model-capabilities-expires-at capabilities))
      (contextWindow . ,(plist-get prepared :context-window))
      (maxContextWindow . ,(chat-model-capabilities--wire-value
                             (chat-model-capabilities-context-window
                              capabilities)))
      (maxOutputTokens . ,(chat-model-capabilities--wire-value
                            (chat-model-capabilities-max-output-tokens
                             capabilities)))
      (supportedOptions . ,(chat-model-capabilities--wire-value
                             (chat-model-capabilities-supported-options
                              capabilities)))
      (thinkingOptions . ,(chat-model-capabilities--wire-value
                            (chat-model-capabilities-thinking-options
                             capabilities)))
      (reasoningEfforts . ,(chat-model-capabilities--wire-value
                             (chat-model-capabilities-reasoning-efforts
                              capabilities)))
      (fixedOptions . ,(chat-model-capabilities--option-facts
                         (let ((fixed
                                (chat-model-capabilities-fixed-options
                                 capabilities)))
                           (unless (eq fixed 'unknown) fixed))))
      (effectiveOptions . ,(chat-model-capabilities--option-facts prepared)))))

(defun chat-model-capabilities--wire-value (value)
  "Encode capability VALUE for JSON persistence."
  (cond ((eq value 'unknown) "unknown")
        ((null value) :json-false)
        ((eq value t) t)
        ((symbolp value) (symbol-name value))
        ((listp value)
         (vconcat (mapcar #'chat-model-capabilities--wire-value value)))
        (t value)))

(defun chat-model-capabilities--unwire-value (value)
  "Decode one persisted capability VALUE."
  (cond ((equal value "unknown") 'unknown)
        ((eq value :json-false) nil)
        ((eq value t) t)
        ((numberp value) value)
        ((listp value)
         (mapcar #'chat-model-capabilities--unwire-value value))
        ((stringp value)
         (or (cdr (assoc value chat-model-capabilities--wire-symbols))
             (error "Unknown persisted capability atom: %s" value)))
        (t (error "Invalid persisted capability value: %S" value))))

(defun chat-model-capabilities--values-to-wire (values)
  "Encode capability plist VALUES as an alist."
  (mapcar (lambda (key)
            (cons (car (rassq key chat-model-capabilities--wire-fields))
                  (chat-model-capabilities--wire-value
                   (plist-get values key))))
          (seq-filter (lambda (key) (plist-member values key))
                      chat-model-capabilities--fields)))

(defun chat-model-capabilities--wire-to-values (wire)
  "Decode capability alist WIRE into a plist."
  (let (seen
        values)
    (unless (listp wire)
      (error "Discovery capabilities must be an object"))
    (dolist (cell wire)
      (unless (and (consp cell) (stringp (car cell)))
        (error "Discovery capability field is invalid: %S" cell))
      (unless (assoc (car cell) chat-model-capabilities--wire-fields)
        (error "Unknown discovery capability field: %s" (car cell)))
      (when (member (car cell) seen)
        (error "Duplicate discovery capability field: %s" (car cell)))
      (push (car cell) seen)
      (let ((key (cdr (assoc (car cell)
                             chat-model-capabilities--wire-fields))))
        (setq values
              (plist-put values key
                         (chat-model-capabilities--unwire-value
                          (cdr cell))))))
    values))

(defun chat-model-discovery--object (value allowed required label)
  "Validate JSON object VALUE for LABEL and return it.

ALLOWED and REQUIRED are exact string field names."
  (unless (listp value)
    (error "%s must be an object" label))
  (let (seen)
    (dolist (cell value)
      (unless (and (consp cell) (stringp (car cell)))
        (error "%s contains an invalid field" label))
      (unless (member (car cell) allowed)
        (error "%s has unknown field: %s" label (car cell)))
      (when (member (car cell) seen)
        (error "%s has duplicate field: %s" label (car cell)))
      (push (car cell) seen))
    (dolist (field required)
      (unless (member field seen)
        (error "%s is missing field: %s" label field))))
  value)

(defun chat-model-discovery--field (object field)
  "Return exact string FIELD from validated JSON OBJECT."
  (cdr (assoc field object)))

(defun chat-model-discovery--provider (name)
  "Return the registered provider named NAME without interning input."
  (unless (stringp name)
    (error "Discovery cache provider must be a string"))
  (let ((entry
         (seq-find (lambda (candidate)
                     (equal name (symbol-name (car candidate))))
                   (and (boundp 'chat-llm-providers) chat-llm-providers))))
    (unless entry
      (error "Discovery cache provider is not registered: %s" name))
    (car entry)))

(defun chat-model-discovery--decode-model (wire)
  "Decode one exact discovered model object WIRE."
  (chat-model-discovery--object
   wire '("id" "capabilities") '("id") "Discovery model")
  (let ((id (chat-model-discovery--field wire "id"))
        (capabilities-cell (assoc "capabilities" wire)))
    (unless (and (stringp id) (not (string-empty-p id)))
      (error "Discovery model id must be a non-empty string"))
    (list :id id
          :capabilities
          (when capabilities-cell
            (chat-model-capabilities--wire-to-values
             (cdr capabilities-cell))))))

(defun chat-model-discovery--decode-entry (wire)
  "Decode one exact provider discovery cache object WIRE."
  (chat-model-discovery--object
   wire '("provider" "fetchedAt" "expiresAt" "models")
   '("provider" "fetchedAt" "expiresAt" "models")
   "Discovery entry")
  (let ((fetched (chat-model-discovery--field wire "fetchedAt"))
        (expires (chat-model-discovery--field wire "expiresAt"))
        (models (chat-model-discovery--field wire "models")))
    (unless (numberp fetched)
      (error "Discovery fetchedAt must be numeric"))
    (unless (numberp expires)
      (error "Discovery expiresAt must be numeric"))
    (unless (listp models)
      (error "Discovery models must be an array"))
    (list :provider
          (chat-model-discovery--provider
           (chat-model-discovery--field wire "provider"))
          :fetched-at fetched
          :expires-at expires
          :models (mapcar #'chat-model-discovery--decode-model models))))

(defun chat-model-discovery--fresh-p (entry)
  "Return non-nil when discovery cache ENTRY is still fresh."
  (and entry
       (numberp (plist-get entry :expires-at))
       (> (plist-get entry :expires-at) (float-time))))

(defun chat-model-discovery--static-models (provider)
  "Return statically configured model ids for PROVIDER."
  (let ((config (and (fboundp 'chat-llm-get-provider-config)
                     (chat-llm-get-provider-config provider))))
    (or (plist-get config :models)
        (when-let* ((model (plist-get config :model)))
          (list model)))))

(defun chat-model-discovery-models (provider)
  "Return fresh discovered models for PROVIDER, or its static fallback."
  (chat-model-discovery-load-cache)
  (let ((entry (gethash provider chat-model-discovery--cache)))
    (if (chat-model-discovery--fresh-p entry)
        (mapcar (lambda (item) (plist-get item :id))
                (plist-get entry :models))
      (chat-model-discovery--static-models provider))))

(defun chat-model-discovery-update (provider models &optional ttl)
  "Store discovered MODELS for PROVIDER for TTL seconds.

Each model is a string or a plist with `:id' and optional `:capabilities'."
  (unless (symbolp provider)
    (error "Discovery provider must be a symbol"))
  (chat-model-discovery--provider (symbol-name provider))
  (let* ((now (float-time))
         (ttl (or ttl chat-model-discovery-cache-ttl))
         (expires (+ now ttl))
         (normalized
          (mapcar (lambda (item)
                    (if (stringp item)
                        (list :id item :capabilities nil)
                      (list :id (plist-get item :id)
                            :capabilities (plist-get item :capabilities))))
                  models)))
    (unless (seq-every-p (lambda (item)
                           (and (stringp (plist-get item :id))
                                (not (string-empty-p (plist-get item :id)))))
                         normalized)
      (error "Discovered model entries require non-empty ids"))
    (setq chat-model-capabilities--registry
          (seq-remove
           (lambda (entry)
             (and (eq provider (plist-get entry :provider))
                  (eq 'discovered (plist-get entry :source))))
           chat-model-capabilities--registry))
    (dolist (item normalized)
      (chat-model-capabilities-register
       provider (plist-get item :id) (plist-get item :capabilities)
       'discovered now expires))
    (puthash provider
             (list :fetched-at now :expires-at expires :models normalized)
             chat-model-discovery--cache)
    (setq chat-model-discovery--loaded t)
    (chat-model-discovery-save-cache)
    normalized))

(defun chat-model-discovery-request (provider callback &optional force)
  "Discover models for PROVIDER and invoke CALLBACK with (MODELS SOURCE).

The optional provider `:discover-models-fn' receives PROVIDER, success and
error callbacks.  Without one, or after an error, static registration is
returned.  A fresh cache wins unless FORCE is non-nil."
  (chat-model-discovery-load-cache)
  (let* ((entry (gethash provider chat-model-discovery--cache))
         (config (and (fboundp 'chat-llm-get-provider-config)
                      (chat-llm-get-provider-config provider)))
         (discover (plist-get config :discover-models-fn))
         (finished nil)
         (finish (lambda (models source)
                   (unless finished
                     (setq finished t)
                     (funcall callback models source)))))
    (cond
     ((and (not force) (chat-model-discovery--fresh-p entry))
      (funcall finish (plist-get entry :models) 'cache))
     ((not (functionp discover))
      (funcall finish
               (mapcar (lambda (id) (list :id id :capabilities nil))
                       (chat-model-discovery--static-models provider))
               'static))
     (t
      (condition-case _err
          (let ((returned
                 (funcall
                  discover provider
                  (lambda (models &optional ttl)
                    (funcall finish
                             (chat-model-discovery-update provider models ttl)
                             'discovered))
                  (lambda (&rest _)
                    (funcall finish
                             (mapcar
                              (lambda (id) (list :id id :capabilities nil))
                              (chat-model-discovery--static-models provider))
                             'static)))))
            (when (and (listp returned) (not finished))
              (funcall finish
                       (chat-model-discovery-update provider returned)
                       'discovered)))
        (error
         (funcall finish
                  (mapcar (lambda (id) (list :id id :capabilities nil))
                          (chat-model-discovery--static-models provider))
                  'static)))))))

(defun chat-model-discovery-save-cache ()
  "Atomically write the current discovery cache."
  (when chat-model-discovery-cache-file
    (let* ((file (expand-file-name chat-model-discovery-cache-file))
           (directory (file-name-directory file))
           (temporary nil)
           (entries nil))
      (maphash
       (lambda (provider entry)
         (push
          `((provider . ,(symbol-name provider))
            (fetchedAt . ,(plist-get entry :fetched-at))
            (expiresAt . ,(plist-get entry :expires-at))
            (models .
                    ,(vconcat
                      (mapcar
                       (lambda (item)
                         (let ((wire `((id . ,(plist-get item :id))))
                               (capabilities (plist-get item :capabilities)))
                           (when capabilities
                             (setq wire
                                   (append
                                    wire
                                    `((capabilities .
                                                    ,(chat-model-capabilities--values-to-wire
                                                      capabilities))))))
                           wire))
                       (plist-get entry :models)))))
          entries))
       chat-model-discovery--cache)
      (make-directory directory t)
      (setq temporary (make-temp-file
                       (expand-file-name ".model-discovery-" directory)))
      (unwind-protect
          (progn
            (with-temp-file temporary
              (insert
               (json-encode
                `((entries . ,(vconcat (nreverse entries))))))
              (insert "\n"))
            (rename-file temporary file t)
            (setq temporary nil))
        (when (and temporary (file-exists-p temporary))
          (delete-file temporary))))))

(defun chat-model-discovery-load-cache ()
  "Load the current exact discovery cache once."
  (unless chat-model-discovery--loaded
    (if (not (and chat-model-discovery-cache-file
                  (file-readable-p chat-model-discovery-cache-file)))
        (setq chat-model-discovery--loaded t)
      (condition-case _err
          (let* ((json-object-type 'alist)
                 (json-array-type 'list)
                 (json-key-type 'string)
                 (json-null :json-null)
                 (json-false :json-false)
                 (document (json-read-file chat-model-discovery-cache-file))
                 decoded)
            (chat-model-discovery--object
             document '("entries") '("entries") "Discovery cache")
            (let ((entries (chat-model-discovery--field document "entries")))
              (unless (listp entries)
                (error "Discovery cache entries must be an array"))
              ;; Decode completely before changing live state.  A damaged
              ;; cache therefore cannot leave a half-loaded registry.
              (setq decoded
                    (mapcar #'chat-model-discovery--decode-entry entries)))
            (dolist (entry decoded)
              (let ((provider (plist-get entry :provider))
                    (fetched (plist-get entry :fetched-at))
                    (expires (plist-get entry :expires-at))
                    (models (plist-get entry :models)))
                (puthash provider
                         (list :fetched-at fetched :expires-at expires
                               :models models)
                         chat-model-discovery--cache)
                (dolist (item models)
                  (chat-model-capabilities-register
                   provider (plist-get item :id)
                   (plist-get item :capabilities)
                   'discovered fetched expires))))
            (setq chat-model-discovery--loaded t))
        (error
         ;; Invalid local cache is disposable; static declarations remain.
         (when (file-exists-p chat-model-discovery-cache-file)
           (delete-file chat-model-discovery-cache-file))
         (setq chat-model-discovery--loaded t))))))

(provide 'chat-model-capabilities)
;;; chat-model-capabilities.el ends here
