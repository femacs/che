;;; che-llm-models.el --- Model capability, context window, and cost registry -*- lexical-binding: t; -*-

;;; Commentary:
;; Central registry mapping model identifiers across providers to their context
;; window size, max output tokens, capability flags (vision, thinking, caching),
;; and approximate per-million-token pricing.  Provides prefix fallback matching
;; so unknown or custom model variants resolve cleanly without crashing.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst che-llm-default-context-window 128000
  "Conservative fallback context window when a model is unregistered.")

(defconst che-llm-default-max-output 8192
  "Conservative fallback max output tokens for unregistered models.")

(defvar che-llm-models--registry (make-hash-table :test 'equal)
  "Hash table mapping lowercase model id or prefix to info plist.")

(defvar che-llm-models--prefixes nil
  "Sorted list (longest first) of registered model prefix entries.")

(defun che-llm-register-model (id info)
  "Register model ID with metadata plist INFO.
INFO keys: :context-window :max-output :capabilities :cost-in :cost-out
:cache-read-cost :default-effort."
  (let ((key (downcase (format "%s" id))))
    (puthash key info che-llm-models--registry)
    (setq che-llm-models--prefixes
          (sort (cons (cons key info)
                      (cl-remove-if (lambda (it) (string= (car it) key))
                                    che-llm-models--prefixes))
                (lambda (a b) (> (length (car a)) (length (car b))))))
    info))

(defun che-llm-models--register-builtins ()
  "Populate built-in model metadata catalog."
  (let ((entries
         '(;; OpenAI
           ("gpt-5" . (:context-window 400000 :max-output 128000
                       :capabilities (vision thinking tools caching)
                       :cost-in 1.25 :cost-out 10.0 :cache-read-cost 0.125
                       :default-effort "medium"))
           ("gpt-4.1" . (:context-window 1047576 :max-output 32768
                         :capabilities (vision tools caching)
                         :cost-in 2.0 :cost-out 8.0 :cache-read-cost 0.5))
           ("gpt-4o" . (:context-window 128000 :max-output 16384
                        :capabilities (vision tools caching)
                        :cost-in 2.5 :cost-out 10.0 :cache-read-cost 1.25))
           ("o3" . (:context-window 200000 :max-output 100000
                    :capabilities (vision thinking tools caching)
                    :cost-in 2.0 :cost-out 8.0 :cache-read-cost 0.5
                    :default-effort "medium"))
           ("o4-mini" . (:context-window 200000 :max-output 100000
                         :capabilities (vision thinking tools caching)
                         :cost-in 1.1 :cost-out 4.4 :cache-read-cost 0.275
                         :default-effort "medium"))
           ;; Anthropic
           ("claude-opus-4" . (:context-window 200000 :max-output 32000
                               :capabilities (vision thinking tools caching)
                               :cost-in 15.0 :cost-out 75.0 :cache-read-cost 1.5
                               :default-effort "high"))
           ("claude-sonnet-4" . (:context-window 200000 :max-output 64000
                                 :capabilities (vision thinking tools caching)
                                 :cost-in 3.0 :cost-out 15.0 :cache-read-cost 0.3
                                 :default-effort "medium"))
           ("claude-3-7-sonnet" . (:context-window 200000 :max-output 64000
                                   :capabilities (vision thinking tools caching)
                                   :cost-in 3.0 :cost-out 15.0 :cache-read-cost 0.3
                                   :default-effort "medium"))
           ("claude-3-5-sonnet" . (:context-window 200000 :max-output 8192
                                   :capabilities (vision tools caching)
                                   :cost-in 3.0 :cost-out 15.0 :cache-read-cost 0.3))
           ("claude-3-5-haiku" . (:context-window 200000 :max-output 8192
                                  :capabilities (vision tools caching)
                                  :cost-in 0.8 :cost-out 4.0 :cache-read-cost 0.08))
           ;; DeepSeek
           ("deepseek-flash" . (:context-window 1048576 :max-output 393216
                                :capabilities (vision thinking tools caching)
                                :default-effort "high"))
           ("deepseek-v4-pro" . (:context-window 1048576 :max-output 393216
                                 :capabilities (vision thinking tools caching)
                                 :default-effort "high"))
           ("deepseek-v4.1-flash" . (:context-window 128000 :max-output 16384
                                     :capabilities (thinking tools caching)
                                     :cost-in 0.2 :cost-out 0.6 :cache-read-cost 0.05
                                     :default-effort "medium"))
           ("deepseek-reasoner" . (:context-window 128000 :max-output 65536
                                   :capabilities (thinking tools caching)
                                   :cost-in 0.55 :cost-out 2.19 :cache-read-cost 0.14
                                   :default-effort "high"))
           ("deepseek-chat" . (:context-window 128000 :max-output 8192
                               :capabilities (tools caching)
                               :cost-in 0.27 :cost-out 1.1 :cache-read-cost 0.07))
           ;; Gemini
           ("gemini-2.5-pro" . (:context-window 1048576 :max-output 65536
                                :capabilities (vision thinking tools caching)
                                :cost-in 1.25 :cost-out 10.0 :cache-read-cost 0.31
                                :default-effort "medium"))
           ("gemini-2.5-flash" . (:context-window 1048576 :max-output 65536
                                  :capabilities (vision thinking tools caching)
                                  :cost-in 0.3 :cost-out 2.5 :cache-read-cost 0.075
                                  :default-effort "medium"))
           ;; Kimi / Qwen / Grok / Mistral / GLM / Doubao
           ("kimi-for-coding" . (:context-window 256000 :max-output 32768
                                 :capabilities (vision thinking tools caching)
                                 :cost-in 0.6 :cost-out 2.5 :cache-read-cost 0.15))
           ("qwen-plus" . (:context-window 131072 :max-output 16384
                           :capabilities (tools caching)
                           :cost-in 0.4 :cost-out 1.2 :cache-read-cost 0.1))
           ("grok-3" . (:context-window 131072 :max-output 16384
                        :capabilities (tools)
                        :cost-in 3.0 :cost-out 15.0))
           ("mistral-large" . (:context-window 128000 :max-output 8192
                               :capabilities (tools)
                               :cost-in 2.0 :cost-out 6.0))
           ("glm-4-plus" . (:context-window 128000 :max-output 4096
                            :capabilities (tools)
                            :cost-in 0.7 :cost-out 0.7))
           ("doubao-pro-32k" . (:context-window 32768 :max-output 4096
                                :capabilities (tools)
                                :cost-in 0.12 :cost-out 0.3)))))
    (dolist (pair entries)
      (che-llm-register-model (car pair) (cdr pair)))))

(che-llm-models--register-builtins)

(defun che-llm-model-info (model &optional _provider)
  "Look up capability/window/cost plist for MODEL using exact then prefix match."
  (when (and model (not (string-empty-p (format "%s" model))))
    (let* ((raw (downcase (format "%s" model)))
           (clean (if (string-match "\\`[^/]+/\\(.*\\)\\'" raw)
                      (match-string 1 raw)
                    raw)))
      (or (gethash raw che-llm-models--registry)
          (gethash clean che-llm-models--registry)
          (cdr (cl-find-if (lambda (pair) (string-prefix-p (car pair) clean))
                           che-llm-models--prefixes))))))

(defun che-llm-model-resolve (model &optional provider)
  "Resolve normalized metadata plist for MODEL under optional PROVIDER.
Always returns a complete plist with safe defaults for unknown models."
  (let ((info (che-llm-model-info model provider)))
    (list :model (if model (format "%s" model) "unknown")
          :provider (if provider (format "%s" provider) nil)
          :context-window (or (and info (plist-get info :context-window))
                              che-llm-default-context-window)
          :max-output (or (and info (plist-get info :max-output))
                          che-llm-default-max-output)
          :capabilities (and info (plist-get info :capabilities))
          :default-effort (and info (plist-get info :default-effort))
          :cost-in (and info (plist-get info :cost-in))
          :cost-out (and info (plist-get info :cost-out))
          :cache-read-cost (and info (plist-get info :cache-read-cost))
          :known-p (not (null info)))))

(defun che-llm-model-context-window (model &optional provider)
  "Return context window size in tokens for MODEL under optional PROVIDER."
  (let ((info (che-llm-model-info model provider)))
    (or (and info (plist-get info :context-window))
        che-llm-default-context-window)))

(defun che-llm-model-max-output (model &optional provider)
  "Return max output tokens for MODEL under optional PROVIDER."
  (let ((info (che-llm-model-info model provider)))
    (or (and info (plist-get info :max-output))
        che-llm-default-max-output)))

(defun che-llm-model-capabilities (model &optional provider)
  "Return capability symbol list for MODEL (e.g. vision, thinking, caching)."
  (let ((info (che-llm-model-info model provider)))
    (and info (plist-get info :capabilities))))

(defun che-llm-model-default-effort (model &optional provider)
  "Return default reasoning effort string for MODEL, or nil."
  (let ((info (che-llm-model-info model provider)))
    (and info (plist-get info :default-effort))))

(defun che-llm-model-cost (model usage &optional provider)
  "Estimate USD cost from USAGE (`che-usage') for MODEL, or nil if unpriced."
  (let ((info (che-llm-model-info model provider)))
    (when (and info usage (plist-get info :cost-in))
      (let* ((cin (or (plist-get info :cost-in) 0.0))
             (cout (or (plist-get info :cost-out) 0.0))
             (ccache (or (plist-get info :cache-read-cost) cin))
             (in-tok (max 0 (- (or (che-usage-input usage) 0)
                               (or (che-usage-cache-read usage) 0))))
             (cr-tok (or (che-usage-cache-read usage) 0))
             (out-tok (or (che-usage-output usage) 0)))
        (+ (* (/ in-tok 1000000.0) cin)
           (* (/ cr-tok 1000000.0) ccache)
           (* (/ out-tok 1000000.0) cout))))))

(provide 'che-llm-models)
;;; che-llm-models.el ends here
