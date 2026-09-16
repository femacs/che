;;; test-chat-model-capabilities.el --- Model capability tests -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'chat-llm)
(require 'chat-model-capabilities)

(defmacro test-chat-model-capabilities--isolated (&rest body)
  "Evaluate BODY with private provider and capability state."
  (declare (indent 0))
  `(let ((chat-llm-providers nil)
         (chat-llm-enabled-providers nil)
         (chat-model-capabilities--registry nil)
         (chat-model-discovery--cache (make-hash-table :test 'eq))
         (chat-model-discovery--loaded t)
         (chat-model-discovery-cache-file nil))
     ,@body))

(ert-deftest chat-model-capabilities-preserve-unknown-as-a-fact ()
  "Missing declarations remain unknown rather than becoming false."
  (test-chat-model-capabilities--isolated
    (chat-llm-register-provider 'caps-unknown :model "m")
    (let ((caps (chat-model-capabilities-resolve 'caps-unknown "m")))
      (should (eq (chat-model-capabilities-stream caps) 'unknown))
      (should (eq (chat-model-capabilities-tools caps) 'unknown))
      (should (eq (chat-model-capabilities-reasoning-replay caps)
                  'unknown)))))

(ert-deftest chat-model-capabilities-rejects-unknown-registration-fields ()
  "Capability declarations cannot silently lose unknown fields."
  (test-chat-model-capabilities--isolated
    (should-error
     (chat-model-capabilities-register
      'caps-unknown "m" '(:invented t) 'static))))

(ert-deftest chat-model-capabilities-resolve-reasoning-replay-mode ()
  "A model-specific continuation mode overlays the provider default."
  (test-chat-model-capabilities--isolated
    (chat-llm-register-provider
     'caps-replay :model "m"
     :capabilities '(:reasoning t :reasoning-replay tool-calls)
     :model-capabilities
     '(("m" . (:reasoning-replay all-assistant))))
    (let ((caps (chat-model-capabilities-resolve 'caps-replay "m")))
      (should (eq (chat-model-capabilities-reasoning-replay caps)
                  'all-assistant)))))

(ert-deftest chat-model-capabilities-resolve-source-priority ()
  "User facts outrank discovery, model static facts and fallback facts."
  (test-chat-model-capabilities--isolated
    (chat-llm-register-provider
     'caps-priority :model "m" :capabilities '(:tools nil))
    (chat-model-capabilities-register
     'caps-priority "m" '(:tools t) 'static)
    (chat-model-capabilities-register
     'caps-priority "m" '(:tools nil) 'discovered)
    (chat-model-capabilities-register
     'caps-priority "m" '(:tools t) 'user)
    ;; Provider refreshes must not erase explicit user declarations.
    (chat-model-capabilities-register-provider
     'caps-priority '(:model "m" :capabilities (:tools nil)))
    (let ((caps (chat-model-capabilities-resolve 'caps-priority "m")))
      (should (eq (chat-model-capabilities-tools caps) t))
      (should (eq (chat-model-capabilities-source caps) 'user)))))

(ert-deftest chat-model-capabilities-reject-known-incompatibilities ()
  "Known unsupported request features fail before transport dispatch."
  (test-chat-model-capabilities--isolated
    (chat-llm-register-provider
     'caps-strict :model "m"
     :capabilities
     '(:stream nil :tools nil :tool-choice nil :reasoning nil
       :context-window 262144
       :input-modalities (text) :structured-output nil
       :max-output-tokens 100))
    (dolist (options
             '((:stream t)
               (:tools [((type . "function"))])
               (:tool-choice "auto")
               (:reasoning t)
               (:modalities (text image))
               (:response-format json-object)
               (:max-tokens 101)))
      (should-error
       (chat-model-capabilities-prepare-options
        'caps-strict "m" options)))))

(ert-deftest chat-model-capabilities-reject-unsupported-tuning-controls ()
  "A declared unsupported tuning control fails instead of disappearing."
  (test-chat-model-capabilities--isolated
    (chat-llm-register-provider
     'caps-options :model "m"
     :capabilities '(:context-window 262144
                     :supported-options (:max-tokens)))
    (should-error
     (chat-model-capabilities-prepare-options
      'caps-options "m" '(:temperature 0 :max-tokens 20)))
    (should-error
     (chat-model-capabilities-prepare-options
      'caps-options "m" '(:top-p 0.5 :max-tokens 20)))
    (should-error
     (chat-model-capabilities-prepare-options
      'caps-options "m" '(:max-tokens 0)))
    (should-error
     (chat-model-capabilities-prepare-options
      'caps-options "m" '(:max-tokens "20")))
    (should (= 20
               (plist-get
                (chat-model-capabilities-prepare-options
                 'caps-options "m" '(:max-tokens 20))
                :max-tokens)))))

(ert-deftest chat-model-capabilities-apply-exact-fixed-options ()
  "A fixed model value is explicit and a conflicting request is rejected."
  (test-chat-model-capabilities--isolated
    (chat-llm-register-provider
     'caps-fixed :model "m"
     :capabilities
     '(:context-window 262144
       :supported-options (:temperature :max-tokens)
       :fixed-options (:temperature 1)))
    (let ((prepared
           (chat-model-capabilities-prepare-options
            'caps-fixed "m" '(:max-tokens 20))))
      (should (= 1 (plist-get prepared :temperature)))
      (should (= 20 (plist-get prepared :max-tokens))))
    (should (= 1
               (plist-get
                (chat-model-capabilities-prepare-options
                 'caps-fixed "m" '(:temperature 1))
                :temperature)))
    (should-error
     (chat-model-capabilities-prepare-options
      'caps-fixed "m" '(:temperature 0.7)))))

(ert-deftest chat-model-capabilities-validate-exact-reasoning-vocabulary ()
  "Thinking and effort values use the exact model vocabulary and conflicts."
  (test-chat-model-capabilities--isolated
    (chat-llm-register-provider
     'caps-reasoning :model "m"
     :capabilities
     '(:reasoning t :context-window 262144
       :supported-options (:thinking :reasoning-effort)
       :thinking-options (enabled disabled)
       :reasoning-efforts (low high)
       :incompatible-options
       ((:thinking disabled :reasoning-effort high))))
    (let ((prepared
           (chat-model-capabilities-prepare-options
            'caps-reasoning "m" '(:thinking t :reasoning-effort "low"))))
      (should (eq t (plist-get prepared :thinking)))
      (should (equal "low" (plist-get prepared :reasoning-effort))))
    (should-error
     (chat-model-capabilities-prepare-options
      'caps-reasoning "m" '(:reasoning-effort medium)))
    (should-error
     (chat-model-capabilities-prepare-options
      'caps-reasoning "m" '(:thinking nil :reasoning-effort high)))))

(ert-deftest chat-model-capabilities-reject-unknown-reasoning-vocabulary ()
  "Reasoning support alone cannot invent an effort vocabulary."
  (test-chat-model-capabilities--isolated
    (chat-llm-register-provider
     'caps-unknown-effort :model "m"
     :capabilities
     '(:reasoning t :context-window 262144
       :supported-options (:reasoning-effort)))
    (should-error
     (chat-model-capabilities-prepare-options
      'caps-unknown-effort "m" '(:reasoning-effort high)))))

(ert-deftest chat-model-capabilities-expose-effective-model-facts ()
  "Effective request facts include exact provenance and applied fixed values."
  (test-chat-model-capabilities--isolated
    (chat-model-capabilities-register
     'caps-facts "m"
     '(:context-window 200 :max-output-tokens 50
       :supported-options (:temperature :max-tokens)
       :fixed-options (:temperature 1))
     'user 100 200)
    (let* ((facts
            (chat-model-capabilities-effective-facts
             'caps-facts "m" '(:context-window 200 :max-tokens 20)))
           (effective (alist-get 'effectiveOptions facts)))
      (should (equal "caps-facts" (alist-get 'provider facts)))
      (should (equal "m" (alist-get 'model facts)))
      (should (equal "user" (alist-get 'source facts)))
      (should (= 200 (alist-get 'contextWindow facts)))
      (should (= 200 (alist-get 'maxContextWindow facts)))
      (should (= 1 (alist-get 'temperature effective)))
      (should (= 20 (alist-get 'max-tokens effective))))))

(ert-deftest chat-model-capabilities-defaults-to-high-not-max ()
  "Exact reasoning models receive the configured safe default."
  (test-chat-model-capabilities--isolated
    (chat-llm-register-provider
     'caps-default-effort :model "m"
     :capabilities
     '(:reasoning t :context-window 262144
       :reasoning-efforts (low high max)
       :supported-options (:reasoning-effort)))
    (let ((prepared
           (chat-model-capabilities-prepare-options
            'caps-default-effort "m" nil)))
      (should (eq 'high (plist-get prepared :reasoning-effort)))
      (should-not (eq 'max (plist-get prepared :reasoning-effort))))))

(ert-deftest chat-model-capabilities-never-allows-max-as-a-default ()
  "Global and provider defaults cannot silently select maximum effort."
  (test-chat-model-capabilities--isolated
    (chat-llm-register-provider
     'caps-no-max-default :model "m"
     :capabilities
     '(:reasoning t :context-window 262144
       :reasoning-efforts (low high max)
       :supported-options (:reasoning-effort)))
    (let ((chat-model-default-reasoning-effort 'max))
      (should-error
       (chat-model-capabilities-prepare-options
        'caps-no-max-default "m" nil)))
    (chat-llm-register-provider
     'caps-provider-max :model "m" :reasoning-effort 'max
     :capabilities
     '(:reasoning t :context-window 262144
       :reasoning-efforts (low high max)
       :supported-options (:reasoning-effort)))
    (should-error
     (chat-model-capabilities-prepare-options
      'caps-provider-max "m" nil))))

(ert-deftest chat-model-capabilities-allows-only-explicit-supported-max ()
  "Maximum effort is opt-in and must belong to the model vocabulary."
  (test-chat-model-capabilities--isolated
    (chat-llm-register-provider
     'caps-explicit-max :model "m"
     :capabilities
     '(:reasoning t :context-window 262144
       :reasoning-efforts (low high max)
       :supported-options (:reasoning-effort)))
    (should
     (eq 'max
         (plist-get
          (chat-model-capabilities-prepare-options
           'caps-explicit-max "m" '(:reasoning-effort max))
          :reasoning-effort)))
    (chat-llm-register-provider
     'caps-no-explicit-max :model "m"
     :capabilities
     '(:reasoning t :context-window 262144
       :reasoning-efforts (low high)
       :supported-options (:reasoning-effort)))
    (should-error
     (chat-model-capabilities-prepare-options
      'caps-no-explicit-max "m" '(:reasoning-effort max)))))

(ert-deftest chat-model-capabilities-validates-256k-and-1m-locally ()
  "Selected context cannot exceed the exact model maximum."
  (test-chat-model-capabilities--isolated
    (chat-llm-register-provider
     'caps-context :model "small" :models '("small" "large" "future")
     :model-capabilities
     '(("small" . (:context-window 262144))
       ("large" . (:context-window 1048576))
       ("future" . (:context-window 2097152))))
    (should
     (= 262144
        (chat-model-capabilities-effective-context-window
         'caps-context "small")))
    (should-error
     (chat-model-capabilities-effective-context-window
      'caps-context "small" '(:context-window 1048576)))
    (should
     (= 1048576
        (chat-model-capabilities-effective-context-window
         'caps-context "large" '(:context-window 1048576))))
    (should
     (= 2097152
        (chat-model-capabilities-effective-context-window
         'caps-context "future" '(:context-window 2097152))))))

(ert-deftest chat-model-capabilities-global-context-selects-1m-without-a-size-branch ()
  "The configurable default reaches capable models and rejects smaller ones."
  (test-chat-model-capabilities--isolated
    (let ((chat-model-default-context-window 1048576))
      (chat-llm-register-provider
       'caps-context :model "large" :models '("large" "small")
       :model-capabilities
       '(("large" . (:context-window 1048576))
         ("small" . (:context-window 262144))))
      (should
       (= 1048576
          (chat-model-capabilities-effective-context-window
           'caps-context "large")))
      (should-error
       (chat-model-capabilities-effective-context-window
        'caps-context "small")))))

(ert-deftest chat-model-capabilities-provider-limit-options-are-facts ()
  "A limit written on the registration is a declared fact, not a missing one.

`:max-output-tokens' was already read from the provider config; a
`:context-window' written there was not, so a provider declared that way
resolved an unknown maximum and the exact preflight -- which every request
and every model selection runs -- refused it for a window nobody had failed
to state."
  (test-chat-model-capabilities--isolated
   (chat-llm-register-provider 'caps-limits :model "m"
                               :context-window 262144
                               :max-output-tokens 32768)
   (let ((caps (chat-model-capabilities-resolve 'caps-limits "m")))
     (should (equal 262144 (chat-model-capabilities-context-window caps)))
     (should (equal 32768 (chat-model-capabilities-max-output-tokens caps))))
   ;; The preflight the selection path runs accepts this provider now, and
   ;; the request receives the declared window.
   (should (chat-model-capabilities-validate-configuration 'caps-limits "m"))
   (should (equal 262144
                  (plist-get
                   (chat-model-capabilities-prepare-options 'caps-limits "m" nil)
                   :context-window)))))

(ert-deftest chat-model-capabilities-recipe-window-outranks-the-option ()
  "A capability recipe states the same limit more precisely, so it wins."
  (test-chat-model-capabilities--isolated
   (chat-llm-register-provider 'caps-limits-recipe :model "m"
                               :context-window 262144
                               :capabilities '(:context-window 128000))
   (should (equal 128000
                  (chat-model-capabilities-context-window
                   (chat-model-capabilities-resolve 'caps-limits-recipe "m"))))))

(ert-deftest chat-model-capabilities-unknown-window-error-names-the-fix ()
  "The refusal says where the missing fact is written down.

Fail-closed is only useful if the reader can see what closes the gap: a
provider whose window nobody declared cannot be requested, and the message
names the declaration rather than leaving them to look for it."
  (test-chat-model-capabilities--isolated
   (chat-llm-register-provider 'caps-fix :model "m")
   (let ((error (should-error
                 (chat-model-capabilities-effective-context-window
                  'caps-fix "m"))))
     (should (string-match-p ":context-window"
                             (error-message-string error))))))

(ert-deftest chat-model-capabilities-rejects-unknown-context-capability ()
  "An undeclared maximum is not treated as an assumed safe window."
  (test-chat-model-capabilities--isolated
    (chat-llm-register-provider 'caps-no-context :model "m")
    (should-error
     (chat-model-capabilities-effective-context-window
      'caps-no-context "m"))))

(ert-deftest chat-model-discovery-round-trips-cache ()
  "Discovered model facts survive a cache write and reload."
  (test-chat-model-capabilities--isolated
    (let ((file (make-temp-file "chat-model-cache-")))
      (unwind-protect
          (let ((chat-model-discovery-cache-file file))
            (chat-llm-register-provider 'caps-cache :model "static")
            (chat-model-discovery-update
             'caps-cache
             '((:id "dynamic-model"
                :capabilities
                (:tools t :reasoning t
                 :supported-options (:thinking :reasoning-effort)
                 :thinking-options (enabled disabled)
                 :reasoning-efforts (low high)
                 :fixed-options (:thinking enabled)
                 :incompatible-options
                 ((:thinking disabled :reasoning-effort high)))))
             600)
            (setq chat-model-capabilities--registry nil
                  chat-model-discovery--cache (make-hash-table :test 'eq)
                  chat-model-discovery--loaded nil)
            (chat-model-discovery-load-cache)
            (should (equal (chat-model-discovery-models 'caps-cache)
                           '("dynamic-model")))
            (should
             (eq t
                 (chat-model-capabilities-tools
                  (chat-model-capabilities-resolve
                   'caps-cache "dynamic-model"))))
            (let ((caps
                   (chat-model-capabilities-resolve
                    'caps-cache "dynamic-model")))
              (should (equal '(enabled disabled)
                             (chat-model-capabilities-thinking-options caps)))
              (should (equal '(low high)
                             (chat-model-capabilities-reasoning-efforts caps)))
              (should (equal '(:thinking enabled)
                             (chat-model-capabilities-fixed-options caps)))
              (should
               (equal '((:thinking disabled :reasoning-effort high))
                      (chat-model-capabilities-incompatible-options caps)))))
        (delete-file file)))))

(ert-deftest chat-model-discovery-discards-inexact-cache ()
  "A cache outside the current exact contract is discarded."
  (test-chat-model-capabilities--isolated
    (let ((file (make-temp-file "chat-model-future-")))
      (unwind-protect
          (let ((chat-model-discovery-cache-file file)
                (chat-model-discovery--loaded nil))
            (with-temp-file file
              (insert "{\"schemaVersion\":999,\"entries\":[]}"))
            (chat-model-discovery-load-cache)
            (should chat-model-discovery--loaded)
            (should-not (file-exists-p file))
            (should (= (hash-table-count chat-model-discovery--cache) 0)))
        (when (file-exists-p file)
          (delete-file file))))))

(ert-deftest chat-model-discovery-rejects-unknown-provider-without-interning ()
  "Cache loading never interns an unregistered provider name."
  (test-chat-model-capabilities--isolated
    (let* ((name "chat-model-cache-never-intern-this-provider")
           (file (make-temp-file "chat-model-provider-")))
      (should-not (intern-soft name))
      (unwind-protect
          (let ((chat-model-discovery-cache-file file)
                (chat-model-discovery--loaded nil))
            (with-temp-file file
              (insert
               (format
                "{\"entries\":[{\"provider\":%S,\"fetchedAt\":1,\"expiresAt\":2,\"models\":[]}]}"
                name)))
            (chat-model-discovery-load-cache)
            (should chat-model-discovery--loaded)
            (should-not (file-exists-p file))
            (should-not (intern-soft name)))
        (when (file-exists-p file)
          (delete-file file))))))

(ert-deftest chat-model-discovery-discards-unknown-capability-fields ()
  "Unknown capability fields invalidate the whole disposable cache."
  (test-chat-model-capabilities--isolated
    (let ((file (make-temp-file "chat-model-capability-")))
      (unwind-protect
          (let ((chat-model-discovery-cache-file file)
                (chat-model-discovery--loaded nil))
            (chat-llm-register-provider 'caps-strict-cache :model "static")
            (with-temp-file file
              (insert
               "{\"entries\":[{\"provider\":\"caps-strict-cache\",\"fetchedAt\":1,\"expiresAt\":2,\"models\":[{\"id\":\"m\",\"capabilities\":{\"invented\":true}}]}]}"))
            (chat-model-discovery-load-cache)
            (should chat-model-discovery--loaded)
            (should-not (file-exists-p file))
            (should (= (hash-table-count chat-model-discovery--cache) 0)))
        (when (file-exists-p file)
          (delete-file file))))))

(ert-deftest chat-model-discovery-uses-provider-hook-and-cache ()
  "Dynamic discovery stores provider results behind the stable API."
  (test-chat-model-capabilities--isolated
    (let (answer)
      (chat-llm-register-provider
       'caps-discovery :models '("static")
       :discover-models-fn
       (lambda (_provider success _error)
         (funcall success
                  '((:id "live" :capabilities (:reasoning t))) 600)))
      (chat-model-discovery-request
       'caps-discovery
       (lambda (models source) (setq answer (list models source))))
      (should (eq (cadr answer) 'discovered))
      (should (equal (plist-get (car (car answer)) :id) "live"))
      (should (equal (chat-model-discovery-models 'caps-discovery)
                     '("live"))))))

(provide 'test-chat-model-capabilities)
;;; test-chat-model-capabilities.el ends here
