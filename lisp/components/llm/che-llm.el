;;; che-llm.el --- Multi-provider async streaming LLM registry & client -*- lexical-binding: t; -*-

;;; Commentary:
;; Unified asynchronous streaming interface across OpenAI Chat Completions,
;; OpenAI Responses, and Anthropic Messages compatible providers.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-config)
(require 'che-kernel)
(require 'che-llm-models)
(require 'che-llm-openai)
(require 'che-llm-anthropic)

(defvar che-llm--providers (make-hash-table :test 'equal)
  "Registry of provider specifications keyed by provider id string.")

(defun che-llm-register-provider (id spec)
  "Register LLM provider ID with configuration plist SPEC.
SPEC supports `:protocol' (`openai', `openai-responses', `anthropic'),
`:base-url', `:default-model', `:env-vars', `:auth-hosts', `:extra-headers',
`:reasoning-replay', and optional `:route-fn'."
  (puthash (format "%s" id) spec che-llm--providers)
  spec)

(defun che-llm-get-provider (id)
  "Look up registered provider specification for ID."
  (gethash (format "%s" id) che-llm--providers))

(defun che-llm-list-providers ()
  "Return sorted list of registered provider id strings."
  (let ((ids nil))
    (maphash (lambda (k _v) (push k ids)) che-llm--providers)
    (sort ids #'string<)))

(defun che-llm--register-builtins ()
  "Populate built-in provider definitions."
  (che-llm-register-provider
   "openai"
   (list :protocol 'openai
         :base-url "https://api.openai.com/v1"
         :default-model "gpt-4.1"
         :env-vars '("OPENAI_API_KEY")
         :auth-hosts '("api.openai.com")))
  (che-llm-register-provider
   "anthropic"
   (list :protocol 'anthropic
         :base-url "https://api.anthropic.com/v1"
         :default-model "claude-sonnet-4-20250514"
         :env-vars '("ANTHROPIC_API_KEY")
         :auth-hosts '("api.anthropic.com")))
  (che-llm-register-provider
   "deepseek"
   (list :protocol 'openai
         :base-url "https://api.deepseek.com/v1"
         :default-model "deepseek-flash"
         :env-vars '("DEEPSEEK_API_KEY")
         :auth-hosts '("api.deepseek.com")
         :reasoning-replay 'all-assistant))
  (che-llm-register-provider
   "deepseek-intl"
   (list :protocol 'openai
         :base-url "https://api.deepseek.com/v1"
         :default-model "deepseek-flash"
         :env-vars '("DEEPSEEK_INTL_API_KEY" "DEEPSEEK_API_KEY")
         :auth-hosts '("api.deepseek.com")
         :reasoning-replay 'all-assistant))
  (che-llm-register-provider
   "kimi-code"
   (list :protocol 'openai
         :base-url "https://api.kimi.com/coding/v1"
         :default-model "kimi-for-coding"
         :env-vars '("KIMI_API_KEY" "MOONSHOT_API_KEY")
         :auth-hosts '("api.kimi.com")
         :reasoning-replay 'all-assistant))
  (che-llm-register-provider
   "gemini"
   (list :protocol 'openai
         :base-url "https://generativelanguage.googleapis.com/v1beta/openai"
         :default-model "gemini-2.5-flash"
         :env-vars '("GEMINI_API_KEY" "GOOGLE_API_KEY")
         :auth-hosts '("generativelanguage.googleapis.com")))
  (che-llm-register-provider
   "qwen"
   (list :protocol 'openai
         :base-url "https://dashscope.aliyuncs.com/compatible-mode/v1"
         :default-model "qwen-plus"
         :env-vars '("DASHSCOPE_API_KEY" "QWEN_API_KEY")
         :auth-hosts '("dashscope.aliyuncs.com")))
  (che-llm-register-provider
   "grok"
   (list :protocol 'openai
         :base-url "https://api.x.ai/v1"
         :default-model "grok-3"
         :env-vars '("XAI_API_KEY" "GROK_API_KEY")
         :auth-hosts '("api.x.ai")))
  (che-llm-register-provider
   "mistral"
   (list :protocol 'openai
         :base-url "https://api.mistral.ai/v1"
         :default-model "mistral-large-latest"
         :env-vars '("MISTRAL_API_KEY")
         :auth-hosts '("api.mistral.ai")))
  (che-llm-register-provider
   "glm"
   (list :protocol 'openai
         :base-url "https://open.bigmodel.cn/api/paas/v4"
         :default-model "glm-4-plus"
         :env-vars '("ZHIPUAI_API_KEY" "GLM_API_KEY")
         :auth-hosts '("open.bigmodel.cn")))
  (che-llm-register-provider
   "doubao"
   (list :protocol 'openai
         :base-url "https://ark.cn-beijing.volces.com/api/v3"
         :default-model "doubao-pro-32k"
         :env-vars '("ARK_API_KEY" "DOUBAO_API_KEY")
         :auth-hosts '("ark.cn-beijing.volces.com"))))

(che-llm--register-builtins)

(defun che-llm--resolve-spec-and-req (req)
  "Resolve provider specification, dynamic route, and API key for REQ."
  (let* ((prov-id (or (plist-get req :provider) "openai"))
         (base-spec (or (che-llm-get-provider prov-id)
                        (list :protocol (or (plist-get req :protocol) 'openai)
                              :base-url (plist-get req :base-url)
                              :default-model (plist-get req :model))))
         (merged-spec (append (when (plist-get req :base-url)
                                (list :base-url (plist-get req :base-url)))
                              (when (plist-get req :protocol)
                                (list :protocol (plist-get req :protocol)))
                              base-spec))
         (routed (if-let* ((rf (plist-get merged-spec :route-fn)))
                     (funcall rf req merged-spec)
                   (list :req req :spec merged-spec)))
         (r-req (copy-sequence (plist-get routed :req)))
         (r-spec (plist-get routed :spec))
         (api-key (che-config-resolve-api-key
                   prov-id
                   (plist-get r-req :api-key)
                   (plist-get r-spec :env-vars)
                   (plist-get r-spec :auth-hosts))))
    (setq r-req (plist-put r-req :api-key api-key))
    (list :req r-req :spec r-spec)))

(defun che-llm-stream (req callbacks)
  "Start an asynchronous streaming LLM request described by REQ and CALLBACKS.
REQ keys: `:provider', `:model', `:messages', `:tools', `:api-key', `:base-url',
`:protocol', `:temperature', `:max-tokens', `:reasoning-effort', `:cwd',
`:session-id', `:first-byte-timeout', `:idle-timeout'.
CALLBACKS keys: `:on-thinking', `:on-text', `:on-tool-call-delta', `:on-usage',
`:on-done', `:on-error'.
Returns cancel handle plist `(:cancel fn)'."
  (let* ((resolved (che-llm--resolve-spec-and-req req))
         (r-req (plist-get resolved :req))
         (r-spec (plist-get resolved :spec))
         (proto (or (plist-get r-spec :protocol) 'openai))
         (http-spec
          (pcase proto
            ('anthropic (che-llm-anthropic-build-request r-req r-spec))
            ('openai-responses (che-llm-openai-build-responses-request r-req r-spec))
            (_ (che-llm-openai-build-chat-request r-req r-spec))))
         (error-delivered nil)
         (http-status nil)
         (retry-after-sec nil)
         (err-body nil)
         (safe-callbacks
          (list
           :on-thinking (plist-get callbacks :on-thinking)
           :on-text (plist-get callbacks :on-text)
           :on-tool-call-delta (plist-get callbacks :on-tool-call-delta)
           :on-usage (plist-get callbacks :on-usage)
           :on-done (plist-get callbacks :on-done)
           :on-error (lambda (err)
                       (unless error-delivered
                         (setq error-delivered t)
                         (when-let* ((cb (plist-get callbacks :on-error)))
                           (funcall cb err))))))
         (parser (if (eq proto 'anthropic)
                     (che-llm-anthropic-make-stream-parser safe-callbacks)
                   (che-llm-openai-make-stream-parser safe-callbacks))))
    (che-host-http-stream
     http-spec
     (lambda (status headers)
       (setq http-status status)
       (when-let* ((ra (and (listp headers) (cdr (assoc "retry-after" headers)))))
         (let ((n (string-to-number (string-trim ra))))
           (when (and (numberp n) (>= n 0)
                      (string-match-p "\\`[0-9]+\\(?:\\.[0-9]+\\)?\\'" (string-trim ra)))
             (setq retry-after-sec n)))))
     (lambda (chunk)
       (if (and http-status (>= http-status 400))
           (push chunk err-body)
         (funcall (plist-get parser :feed) chunk)))
     (lambda ()
       (if (and http-status (>= http-status 400))
           (unless error-delivered
             (setq error-delivered t)
             (when-let* ((cb (plist-get callbacks :on-error)))
               (funcall cb (list :type 'http-error
                                 :status http-status
                                 :retry-after retry-after-sec
                                 :message (format "HTTP %s: %s"
                                                  http-status
                                                  (apply #'concat (nreverse err-body)))))))
         (unless error-delivered
           (funcall (plist-get parser :finish)))))
     (lambda (err)
       (unless error-delivered
         (setq error-delivered t)
         (when-let* ((cb (plist-get callbacks :on-error)))
           (funcall cb err)))))))

(defun che-llm-register (ctx)
  "Register the multi-provider LLM client on kernel context CTX."
  (che-kernel-register
   ctx
   (list :name 'llm
         :purpose "Stream model requests through provider adapters."
         :provides '(llm)
         :requires '()
         :activate
         (lambda (_fiber)
           (list
            (cons 'llm
                  (lambda (op &rest args)
                    (pcase op
                      ('register-provider (apply #'che-llm-register-provider args))
                      ('get-provider (apply #'che-llm-get-provider args))
                      ('list-providers (che-llm-list-providers))
                      ('stream (apply #'che-llm-stream args))
                      (_ (error "Unknown llm op: %S" op))))))))))

(provide 'che-llm)
;;; che-llm.el ends here
