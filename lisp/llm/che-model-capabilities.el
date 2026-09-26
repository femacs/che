;;; che-model-capabilities.el --- Model capability facts -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; Author: che contributors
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
(require 'che-content)

(declare-function che-llm-get-provider-config "che-llm" (provider))
(declare-function che-message-parts "che-session" (message))

(defgroup che-model-capabilities nil
  "Model capability declarations and discovery cache."
  :group 'che-llm)

(defcustom che-model-discovery-cache-file
  (expand-file-name "model-discovery.json" (expand-file-name "~/.che/"))
  "Cache of dynamically discovered model capability facts."
  :type 'file
  :group 'che-model-capabilities)

(defcustom che-model-discovery-cache-ttl 86400
  "Default lifetime in seconds for dynamically discovered model facts."
  :type 'integer
  :group 'che-model-capabilities)

(defcustom che-model-default-context-window 262144
  "Default selected context window in tokens.

This is a request budget, not a claim about model capability.  The selected
provider/model must declare an exact maximum at least this large or request
preflight fails.  Provider config or request option `:context-window' may
select a different positive integer, which leaves room for 1M and future
larger windows without adding size-specific branches."
  :type '(integer :tag "Tokens")
  :group 'che-model-capabilities)

(defcustom che-model-default-reasoning-effort 'high
  "Default reasoning effort for models with an exact effort vocabulary.

The default deliberately cannot be `max'.  `max' remains available as an
explicit request choice when the selected model declares it."
  :type '(choice (const none) (const minimal) (const low) (const medium)
                 (const high) (const xhigh) (const ultra))
  :group 'che-model-capabilities)

(cl-defstruct
    (che-model-capabilities
     (:constructor
      che-model-capabilities-create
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

(defconst che-model-capabilities--fields
  '(:stream :tools :tool-choice :reasoning :reasoning-replay
    :thinking-options :reasoning-efforts :input-modalities
    :structured-output :context-window :max-output-tokens
    :supported-options :fixed-options :incompatible-options)
  "Capability keys accepted in registration plists.")

(defconst che-model-capabilities--tuning-options
  '(:temperature :top-p :presence-penalty :frequency-penalty
    :reasoning :reasoning-effort :thinking :max-tokens)
  "Request tuning keys governed by exact model capability facts.")

(defconst che-model-capabilities--configuration-options
  (append che-model-capabilities--tuning-options '(:context-window))
  "Model configuration keys recorded in effective request facts.")

(defconst che-model-capabilities--wire-symbols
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
              che-model-capabilities--tuning-options))
  "Closed mapping from persisted capability atoms to Lisp symbols.")

(defconst che-model-capabilities--wire-fields
  (mapcar (lambda (key)
            (cons (substring (symbol-name key) 1) key))
          che-model-capabilities--fields)
  "Exact persisted field names for model capability facts.")

(defvar che-model-capabilities--registry nil
  "Capability declarations before source-priority resolution.")

(defvar che-model-discovery--cache (make-hash-table :test 'eq)
  "Provider symbols to discovery cache entries.")

(defvar che-model-discovery--loaded nil
  "Whether `che-model-discovery-cache-file' has been read.")

(defun che-model-capabilities--source-priority (source)
  "Return merge priority for capability SOURCE."
  (pcase source
    ('fallback 0)
    ('static 10)
    ('discovered 20)
    ('user 30)
    (_ 0)))

(defun che-model-capabilities--clean-values (values)
  "Return the supported capability entries from plist VALUES."
  (let ((remaining values)
        seen
        clean)
    (while remaining
      (unless (and (keywordp (car remaining)) (cdr remaining))
        (error "Capability facts must be a complete keyword plist: %S" values))
      (let ((key (pop remaining))
            (value (pop remaining)))
        (unless (memq key che-model-capabilities--fields)
          (error "Unknown model capability: %s" key))
        (when (memq key seen)
          (error "Duplicate model capability: %s" key))
        (push key seen)
        (setq clean (plist-put clean key value))))
    clean))

(defun che-model-capabilities-register
    (provider model values &optional source updated-at expires-at)
  "Register capability VALUES for PROVIDER and optional MODEL.

SOURCE is `fallback', `static', `discovered' or `user'.  A declaration
with the same provider, model and source replaces the earlier one."
  (unless (symbolp provider)
    (error "Capability provider must be a symbol: %S" provider))
  (unless (or (null model) (stringp model))
    (error "Capability model must be a string or nil: %S" model))
  (let ((source (or source 'static)))
    (setq che-model-capabilities--registry
          (cons (list :provider provider
                      :model model
                      :source source
                      :updated-at updated-at
                      :expires-at expires-at
                      :values (che-model-capabilities--clean-values values))
                (seq-remove
                 (lambda (entry)
                   (and (eq provider (plist-get entry :provider))
                        (equal model (plist-get entry :model))
                        (eq source (plist-get entry :source))))
                 che-model-capabilities--registry)))))

(defun che-model-capabilities-register-provider (provider config)
  "Register capability facts carried by provider CONFIG for PROVIDER."
  (setq che-model-capabilities--registry
        (seq-remove
         (lambda (entry)
           (and (eq provider (plist-get entry :provider))
                (memq (plist-get entry :source) '(fallback static))))
         che-model-capabilities--registry))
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
    (che-model-capabilities-register provider nil values source)
    (dolist (entry (plist-get config :model-capabilities))
      (che-model-capabilities-register
       provider (car entry) (cdr entry) source))))

(defun che-model-capabilities--entry-less-p (left right)
  "Return non-nil when LEFT should be applied before RIGHT."
  (let ((lp (che-model-capabilities--source-priority
             (plist-get left :source)))
        (rp (che-model-capabilities--source-priority
             (plist-get right :source))))
    (if (= lp rp)
        (and (null (plist-get left :model))
             (plist-get right :model))
      (< lp rp))))

(defun che-model-capabilities--set (capabilities key value)
  "Set KEY on CAPABILITIES to VALUE."
  (pcase key
    (:stream (setf (che-model-capabilities-stream capabilities) value))
    (:tools (setf (che-model-capabilities-tools capabilities) value))
    (:tool-choice
     (setf (che-model-capabilities-tool-choice capabilities) value))
    (:reasoning
     (setf (che-model-capabilities-reasoning capabilities) value))
    (:reasoning-replay
     (setf (che-model-capabilities-reasoning-replay capabilities) value))
    (:thinking-options
     (setf (che-model-capabilities-thinking-options capabilities) value))
    (:reasoning-efforts
     (setf (che-model-capabilities-reasoning-efforts capabilities) value))
    (:input-modalities
     (setf (che-model-capabilities-input-modalities capabilities) value))
    (:structured-output
     (setf (che-model-capabilities-structured-output capabilities) value))
    (:context-window
     (setf (che-model-capabilities-context-window capabilities) value))
    (:max-output-tokens
     (setf (che-model-capabilities-max-output-tokens capabilities) value))
    (:supported-options
     (setf (che-model-capabilities-supported-options capabilities) value))
    (:fixed-options
     (setf (che-model-capabilities-fixed-options capabilities) value))
    (:incompatible-options
     (setf (che-model-capabilities-incompatible-options capabilities) value))))

(defun che-model-capabilities-resolve (provider &optional model)
  "Resolve capability facts for PROVIDER and optional MODEL."
  (che-model-discovery-load-cache)
  (let* ((entries
          (seq-filter
           (lambda (entry)
             (and (eq provider (plist-get entry :provider))
                  (or (null (plist-get entry :model))
                      (equal model (plist-get entry :model)))))
           che-model-capabilities--registry))
         (ordered (sort (copy-sequence entries)
                        #'che-model-capabilities--entry-less-p))
         (resolved (che-model-capabilities-create
                    :provider provider :model model))
         (sources nil))
    (dolist (entry ordered)
      (let ((values (plist-get entry :values)))
        (dolist (key che-model-capabilities--fields)
          (when (and (plist-member values key)
                     (not (eq 'unknown (plist-get values key))))
            (che-model-capabilities--set resolved key (plist-get values key))))
        (when values
          (push (plist-get entry :source) sources)
          (setf (che-model-capabilities-updated-at resolved)
                (or (plist-get entry :updated-at)
                    (che-model-capabilities-updated-at resolved)))
          (setf (che-model-capabilities-expires-at resolved)
                (or (plist-get entry :expires-at)
                    (che-model-capabilities-expires-at resolved))))))
    (setf (che-model-capabilities-source resolved)
          (or (car sources) 'unknown))
    resolved))

(defun che-model-capability (capabilities key)
  "Return capability KEY from CAPABILITIES."
  (pcase key
    (:stream (che-model-capabilities-stream capabilities))
    (:tools (che-model-capabilities-tools capabilities))
    (:tool-choice (che-model-capabilities-tool-choice capabilities))
    (:reasoning (che-model-capabilities-reasoning capabilities))
    (:reasoning-replay
     (che-model-capabilities-reasoning-replay capabilities))
    (:thinking-options
     (che-model-capabilities-thinking-options capabilities))
    (:reasoning-efforts
     (che-model-capabilities-reasoning-efforts capabilities))
    (:input-modalities (che-model-capabilities-input-modalities capabilities))
    (:structured-output
     (che-model-capabilities-structured-output capabilities))
    (:context-window (che-model-capabilities-context-window capabilities))
    (:max-output-tokens
     (che-model-capabilities-max-output-tokens capabilities))
    (:supported-options
     (che-model-capabilities-supported-options capabilities))
    (:fixed-options
     (che-model-capabilities-fixed-options capabilities))
    (:incompatible-options
     (che-model-capabilities-incompatible-options capabilities))
    (_ (error "Unknown model capability: %S" key))))

(defun che-model-capability-supported-p (capabilities key)
  "Return non-nil only when CAPABILITIES explicitly supports KEY."
  (eq t (che-model-capability capabilities key)))

(defun che-model-capabilities-message-modalities (messages)
  "Return distinct model input modalities required by MESSAGES."
  (delete-dups
   (apply #'append
          (mapcar
           (lambda (message)
             (mapcar #'che-content-part-required-modality
                     (che-message-parts message)))
           messages))))

(defun che-model-capabilities-validate-messages
    (provider model messages)
  "Validate that PROVIDER MODEL accepts all content in MESSAGES."
  (let* ((capabilities (che-model-capabilities-resolve provider model))
         (supported (che-model-capabilities-input-modalities capabilities))
         (required (delq 'text
                         (che-model-capabilities-message-modalities messages))))
    (dolist (modality required)
      (cond
       ((eq supported 'unknown)
        (error "Input capability is unknown for %s/%s; cannot send %s"
               provider model modality))
       ((not (memq modality supported))
        (error "Model %s/%s does not support %s input"
               provider model modality))))
    capabilities))

(defun che-model-capabilities--requested-mode (value)
  "Normalize requested capability VALUE to a symbol."
  (cond ((symbolp value) value)
        ((stringp value) (intern value))
        (t value)))

(defun che-model-capabilities--normalized-option-value (key value)
  "Return VALUE in the comparison form used for tuning option KEY."
  (if (eq key :thinking)
      (cond ((eq value t) 'enabled)
            ((null value) 'disabled)
            (t (che-model-capabilities--requested-mode value)))
    (che-model-capabilities--requested-mode value)))

(defun che-model-capabilities--validate-enumerated-option
    (provider model prepared key vocabulary label)
  "Validate PREPARED KEY against exact VOCABULARY for PROVIDER MODEL.

LABEL names the setting in diagnostics."
  (when (plist-member prepared key)
    (let ((requested
           (che-model-capabilities--normalized-option-value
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

(defun che-model-capabilities-effective-context-window
    (provider model &optional options)
  "Return the validated selected context window for PROVIDER MODEL.

OPTIONS `:context-window' overrides provider configuration, which overrides
`che-model-default-context-window'.  The model's `:context-window'
capability is its exact maximum.  Unknown maxima and oversize selections fail
locally before any provider request is started."
  (let* ((config (che-llm-get-provider-config provider))
         (selected
          (cond
           ((plist-member options :context-window)
            (plist-get options :context-window))
           ((plist-member config :context-window)
            (plist-get config :context-window))
           (t che-model-default-context-window)))
         (capabilities (che-model-capabilities-resolve provider model))
         (maximum (che-model-capabilities-context-window capabilities)))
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

(defun che-model-capabilities--inject-default-reasoning-effort
    (provider model prepared vocabulary)
  "Inject the configured non-max effort into PREPARED for PROVIDER MODEL.

VOCABULARY must be exact before a default is injected.  An explicit request
value, including `max', always wins and is validated separately."
  (if (plist-member prepared :reasoning-effort)
      prepared
    (let* ((config (che-llm-get-provider-config provider))
           (configured-p (plist-member config :reasoning-effort))
           (effort (if configured-p
                       (plist-get config :reasoning-effort)
                     che-model-default-reasoning-effort)))
      (when (eq (che-model-capabilities--requested-mode effort) 'max)
        (error "Default reasoning effort must not be max for %s/%s"
               provider model))
      (if (listp vocabulary)
          (plist-put prepared :reasoning-effort effort)
        (if configured-p
            (plist-put prepared :reasoning-effort effort)
          prepared)))))

(defun che-model-capabilities--apply-fixed-options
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
                            (che-model-capabilities--normalized-option-value
                             key (plist-get prepared key))
                            (che-model-capabilities--normalized-option-value
                             key value))))
             (error "Model %s on %s requires %s to be %S"
                    model provider key value))
           (setq prepared (plist-put prepared key value)))
  prepared)

(defun che-model-capabilities--reject-incompatible-options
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
              (che-model-capabilities--normalized-option-value
               left-key (plist-get prepared left-key))
              (che-model-capabilities--normalized-option-value
               left-key left-value))
             (equal
              (che-model-capabilities--normalized-option-value
               right-key (plist-get prepared right-key))
              (che-model-capabilities--normalized-option-value
               right-key right-value)))
        (error "Model %s on %s rejects %s=%S with %s=%S"
               model provider left-key left-value right-key right-value)))))

(defun che-model-capabilities-prepare-options (provider model options)
  "Validate and normalize request OPTIONS for PROVIDER and MODEL.

Known unsupported or unknown tuning values signal before dispatch.  Exact
fixed values are injected only when the caller did not provide a conflicting
value.  Unknown facts remain visible and never authorize a silent fallback."
  (let* ((capabilities (che-model-capabilities-resolve provider model))
         (prepared (copy-tree options))
         (stream (che-model-capabilities-stream capabilities))
         (tools (che-model-capabilities-tools capabilities))
         (choices (che-model-capabilities-tool-choice capabilities))
         (structured (che-model-capabilities-structured-output capabilities))
         (reasoning (che-model-capabilities-reasoning capabilities))
         (thinking-options
          (che-model-capabilities-thinking-options capabilities))
         (reasoning-efforts
          (che-model-capabilities-reasoning-efforts capabilities))
         (modalities (che-model-capabilities-input-modalities capabilities))
         (max-output (che-model-capabilities-max-output-tokens capabilities))
         (supported (che-model-capabilities-supported-options capabilities))
         (fixed (che-model-capabilities-fixed-options capabilities))
         (incompatible
          (che-model-capabilities-incompatible-options capabilities)))
    (setq prepared
          (che-model-capabilities--apply-fixed-options
           provider model prepared fixed))
    (setq prepared
          (che-model-capabilities--inject-default-reasoning-effort
           provider model prepared reasoning-efforts))
    (setq prepared
          (plist-put prepared :context-window
                     (che-model-capabilities-effective-context-window
                      provider model prepared)))
    (when (and (plist-get prepared :stream) (null stream))
      (error "Model %s on %s does not support streaming" model provider))
    (when (and (plist-get prepared :tools) (null tools))
      (error "Model %s on %s does not support tools" model provider))
    (when-let* ((choice (plist-get prepared :tool-choice)))
      (let ((choice (che-model-capabilities--requested-mode choice)))
        (cond
         ((null choices)
          (error "Model %s on %s does not support tool choice" model provider))
         ((and (listp choices) (not (memq choice choices)))
          (error "Model %s on %s does not support tool choice %s"
                 model provider choice)))))
    (when-let* ((format (plist-get prepared :response-format)))
      (let ((mode (che-model-capabilities--requested-mode format)))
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
    (che-model-capabilities--validate-enumerated-option
     provider model prepared :thinking thinking-options "thinking mode")
    (che-model-capabilities--validate-enumerated-option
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
    (dolist (key che-model-capabilities--tuning-options)
      (when (and (plist-member prepared key)
                 (not (and (listp supported) (memq key supported)))
                 (not (and (listp fixed) (plist-member fixed key))))
        (if (eq supported 'unknown)
            (error "Exact support for option %s is unknown for %s/%s"
                   key provider model)
          (error "Model %s on %s does not support option %s"
                 model provider key))))
    (che-model-capabilities--reject-incompatible-options
     provider model prepared incompatible)
    prepared))

(defun che-model-capabilities-validate-configuration (provider model)
  "Validate the configured defaults for PROVIDER MODEL and return t.

This runs the same strict preflight used by requests, with no per-request
overrides.  Model-selection UIs use it so an unsupported effort or context
window is rejected while configuring the target, before it can become a
pending Session choice."
  (che-model-capabilities-prepare-options provider model nil)
  t)

(defun che-model-capabilities--option-facts (options)
  "Return bounded JSON-safe tuning facts from OPTIONS."
  (let (facts)
    (dolist (key che-model-capabilities--configuration-options
                 (nreverse facts))
      (when (plist-member options key)
        (push (cons (intern (substring (symbol-name key) 1))
                    (che-model-capabilities--wire-value
                     (plist-get options key)))
              facts)))))

(defun che-model-capabilities-effective-facts (provider model options)
  "Return exact public model and effective tuning facts for one request."
  (let* ((capabilities (che-model-capabilities-resolve provider model))
         (prepared
          (che-model-capabilities-prepare-options provider model options)))
    `((provider . ,(symbol-name provider))
      (model . ,model)
      (source . ,(symbol-name
                   (che-model-capabilities-source capabilities)))
      (updatedAt . ,(che-model-capabilities-updated-at capabilities))
      (expiresAt . ,(che-model-capabilities-expires-at capabilities))
      (contextWindow . ,(plist-get prepared :context-window))
      (maxContextWindow . ,(che-model-capabilities--wire-value
                             (che-model-capabilities-context-window
                              capabilities)))
      (maxOutputTokens . ,(che-model-capabilities--wire-value
                            (che-model-capabilities-max-output-tokens
                             capabilities)))
      (supportedOptions . ,(che-model-capabilities--wire-value
                             (che-model-capabilities-supported-options
                              capabilities)))
      (thinkingOptions . ,(che-model-capabilities--wire-value
                            (che-model-capabilities-thinking-options
                             capabilities)))
      (reasoningEfforts . ,(che-model-capabilities--wire-value
                             (che-model-capabilities-reasoning-efforts
                              capabilities)))
      (fixedOptions . ,(che-model-capabilities--option-facts
                         (let ((fixed
                                (che-model-capabilities-fixed-options
                                 capabilities)))
                           (unless (eq fixed 'unknown) fixed))))
      (effectiveOptions . ,(che-model-capabilities--option-facts prepared)))))

(defun che-model-capabilities--wire-value (value)
  "Encode capability VALUE for JSON persistence."
  (cond ((eq value 'unknown) "unknown")
        ((null value) :json-false)
        ((eq value t) t)
        ((symbolp value) (symbol-name value))
        ((listp value)
         (vconcat (mapcar #'che-model-capabilities--wire-value value)))
        (t value)))

(defun che-model-capabilities--unwire-value (value)
  "Decode one persisted capability VALUE."
  (cond ((equal value "unknown") 'unknown)
        ((eq value :json-false) nil)
        ((eq value t) t)
        ((numberp value) value)
        ((listp value)
         (mapcar #'che-model-capabilities--unwire-value value))
        ((stringp value)
         (or (cdr (assoc value che-model-capabilities--wire-symbols))
             (error "Unknown persisted capability atom: %s" value)))
        (t (error "Invalid persisted capability value: %S" value))))

(defun che-model-capabilities--values-to-wire (values)
  "Encode capability plist VALUES as an alist."
  (mapcar (lambda (key)
            (cons (car (rassq key che-model-capabilities--wire-fields))
                  (che-model-capabilities--wire-value
                   (plist-get values key))))
          (seq-filter (lambda (key) (plist-member values key))
                      che-model-capabilities--fields)))

(defun che-model-capabilities--wire-to-values (wire)
  "Decode capability alist WIRE into a plist."
  (let (seen
        values)
    (unless (listp wire)
      (error "Discovery capabilities must be an object"))
    (dolist (cell wire)
      (unless (and (consp cell) (stringp (car cell)))
        (error "Discovery capability field is invalid: %S" cell))
      (unless (assoc (car cell) che-model-capabilities--wire-fields)
        (error "Unknown discovery capability field: %s" (car cell)))
      (when (member (car cell) seen)
        (error "Duplicate discovery capability field: %s" (car cell)))
      (push (car cell) seen)
      (let ((key (cdr (assoc (car cell)
                             che-model-capabilities--wire-fields))))
        (setq values
              (plist-put values key
                         (che-model-capabilities--unwire-value
                          (cdr cell))))))
    values))

(defun che-model-discovery--object (value allowed required label)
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

(defun che-model-discovery--field (object field)
  "Return exact string FIELD from validated JSON OBJECT."
  (cdr (assoc field object)))

(defun che-model-discovery--provider (name)
  "Return the registered provider named NAME without interning input."
  (unless (stringp name)
    (error "Discovery cache provider must be a string"))
  (let ((entry
         (seq-find (lambda (candidate)
                     (equal name (symbol-name (car candidate))))
                   (and (boundp 'che-llm-providers) che-llm-providers))))
    (unless entry
      (error "Discovery cache provider is not registered: %s" name))
    (car entry)))

(defun che-model-discovery--decode-model (wire)
  "Decode one exact discovered model object WIRE."
  (che-model-discovery--object
   wire '("id" "capabilities") '("id") "Discovery model")
  (let ((id (che-model-discovery--field wire "id"))
        (capabilities-cell (assoc "capabilities" wire)))
    (unless (and (stringp id) (not (string-empty-p id)))
      (error "Discovery model id must be a non-empty string"))
    (list :id id
          :capabilities
          (when capabilities-cell
            (che-model-capabilities--wire-to-values
             (cdr capabilities-cell))))))

(defun che-model-discovery--decode-entry (wire)
  "Decode one exact provider discovery cache object WIRE."
  (che-model-discovery--object
   wire '("provider" "fetchedAt" "expiresAt" "models")
   '("provider" "fetchedAt" "expiresAt" "models")
   "Discovery entry")
  (let ((fetched (che-model-discovery--field wire "fetchedAt"))
        (expires (che-model-discovery--field wire "expiresAt"))
        (models (che-model-discovery--field wire "models")))
    (unless (numberp fetched)
      (error "Discovery fetchedAt must be numeric"))
    (unless (numberp expires)
      (error "Discovery expiresAt must be numeric"))
    (unless (listp models)
      (error "Discovery models must be an array"))
    (list :provider
          (che-model-discovery--provider
           (che-model-discovery--field wire "provider"))
          :fetched-at fetched
          :expires-at expires
          :models (mapcar #'che-model-discovery--decode-model models))))

(defun che-model-discovery--fresh-p (entry)
  "Return non-nil when discovery cache ENTRY is still fresh."
  (and entry
       (numberp (plist-get entry :expires-at))
       (> (plist-get entry :expires-at) (float-time))))

(defun che-model-discovery--static-models (provider)
  "Return statically configured model ids for PROVIDER."
  (let ((config (and (fboundp 'che-llm-get-provider-config)
                     (che-llm-get-provider-config provider))))
    (or (plist-get config :models)
        (when-let* ((model (plist-get config :model)))
          (list model)))))

(defun che-model-discovery-models (provider)
  "Return fresh discovered models for PROVIDER, or its static fallback."
  (che-model-discovery-load-cache)
  (let ((entry (gethash provider che-model-discovery--cache)))
    (if (che-model-discovery--fresh-p entry)
        (mapcar (lambda (item) (plist-get item :id))
                (plist-get entry :models))
      (che-model-discovery--static-models provider))))

(defun che-model-discovery-update (provider models &optional ttl)
  "Store discovered MODELS for PROVIDER for TTL seconds.

Each model is a string or a plist with `:id' and optional `:capabilities'."
  (unless (symbolp provider)
    (error "Discovery provider must be a symbol"))
  (che-model-discovery--provider (symbol-name provider))
  (let* ((now (float-time))
         (ttl (or ttl che-model-discovery-cache-ttl))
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
    (setq che-model-capabilities--registry
          (seq-remove
           (lambda (entry)
             (and (eq provider (plist-get entry :provider))
                  (eq 'discovered (plist-get entry :source))))
           che-model-capabilities--registry))
    (dolist (item normalized)
      (che-model-capabilities-register
       provider (plist-get item :id) (plist-get item :capabilities)
       'discovered now expires))
    (puthash provider
             (list :fetched-at now :expires-at expires :models normalized)
             che-model-discovery--cache)
    (setq che-model-discovery--loaded t)
    (che-model-discovery-save-cache)
    normalized))

(defun che-model-discovery-request (provider callback &optional force)
  "Discover models for PROVIDER and invoke CALLBACK with (MODELS SOURCE).

The optional provider `:discover-models-fn' receives PROVIDER, success and
error callbacks.  Without one, or after an error, static registration is
returned.  A fresh cache wins unless FORCE is non-nil."
  (che-model-discovery-load-cache)
  (let* ((entry (gethash provider che-model-discovery--cache))
         (config (and (fboundp 'che-llm-get-provider-config)
                      (che-llm-get-provider-config provider)))
         (discover (plist-get config :discover-models-fn))
         (finished nil)
         (finish (lambda (models source)
                   (unless finished
                     (setq finished t)
                     (funcall callback models source)))))
    (cond
     ((and (not force) (che-model-discovery--fresh-p entry))
      (funcall finish (plist-get entry :models) 'cache))
     ((not (functionp discover))
      (funcall finish
               (mapcar (lambda (id) (list :id id :capabilities nil))
                       (che-model-discovery--static-models provider))
               'static))
     (t
      (condition-case _err
          (let ((returned
                 (funcall
                  discover provider
                  (lambda (models &optional ttl)
                    (funcall finish
                             (che-model-discovery-update provider models ttl)
                             'discovered))
                  (lambda (&rest _)
                    (funcall finish
                             (mapcar
                              (lambda (id) (list :id id :capabilities nil))
                              (che-model-discovery--static-models provider))
                             'static)))))
            (when (and (listp returned) (not finished))
              (funcall finish
                       (che-model-discovery-update provider returned)
                       'discovered)))
        (error
         (funcall finish
                  (mapcar (lambda (id) (list :id id :capabilities nil))
                          (che-model-discovery--static-models provider))
                  'static)))))))

(defun che-model-discovery-save-cache ()
  "Atomically write the current discovery cache."
  (when che-model-discovery-cache-file
    (let* ((file (expand-file-name che-model-discovery-cache-file))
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
                                                    ,(che-model-capabilities--values-to-wire
                                                      capabilities))))))
                           wire))
                       (plist-get entry :models)))))
          entries))
       che-model-discovery--cache)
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

(defun che-model-discovery-load-cache ()
  "Load the current exact discovery cache once."
  (unless che-model-discovery--loaded
    (if (not (and che-model-discovery-cache-file
                  (file-readable-p che-model-discovery-cache-file)))
        (setq che-model-discovery--loaded t)
      (condition-case _err
          (let* ((json-object-type 'alist)
                 (json-array-type 'list)
                 (json-key-type 'string)
                 (json-null :json-null)
                 (json-false :json-false)
                 (document (json-read-file che-model-discovery-cache-file))
                 decoded)
            (che-model-discovery--object
             document '("entries") '("entries") "Discovery cache")
            (let ((entries (che-model-discovery--field document "entries")))
              (unless (listp entries)
                (error "Discovery cache entries must be an array"))
              ;; Decode completely before changing live state.  A damaged
              ;; cache therefore cannot leave a half-loaded registry.
              (setq decoded
                    (mapcar #'che-model-discovery--decode-entry entries)))
            (dolist (entry decoded)
              (let ((provider (plist-get entry :provider))
                    (fetched (plist-get entry :fetched-at))
                    (expires (plist-get entry :expires-at))
                    (models (plist-get entry :models)))
                (puthash provider
                         (list :fetched-at fetched :expires-at expires
                               :models models)
                         che-model-discovery--cache)
                (dolist (item models)
                  (che-model-capabilities-register
                   provider (plist-get item :id)
                   (plist-get item :capabilities)
                   'discovered fetched expires))))
            (setq che-model-discovery--loaded t))
        (error
         ;; Invalid local cache is disposable; static declarations remain.
         (when (file-exists-p che-model-discovery-cache-file)
           (delete-file che-model-discovery-cache-file))
         (setq che-model-discovery--loaded t))))))

(provide 'che-model-capabilities)
;;; che-model-capabilities.el ends here
