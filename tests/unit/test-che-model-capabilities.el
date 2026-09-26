;;; test-che-model-capabilities.el --- Model capability tests -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'che-llm)
(require 'che-model-capabilities)

(defmacro test-che-model-capabilities--isolated (&rest body)
  "Evaluate BODY with private provider and capability state."
  (declare (indent 0))
  `(let ((che-llm-providers nil)
         (che-llm-enabled-providers nil)
         (che-model-capabilities--registry nil)
         (che-model-discovery--cache (make-hash-table :test 'eq))
         (che-model-discovery--loaded t)
         (che-model-discovery-cache-file nil))
     ,@body))

(ert-deftest che-model-capabilities-preserve-unknown-as-a-fact ()
  "Missing declarations remain unknown rather than becoming false."
  (test-che-model-capabilities--isolated
    (che-llm-register-provider 'caps-unknown :model "m")
    (let ((caps (che-model-capabilities-resolve 'caps-unknown "m")))
      (should (eq (che-model-capabilities-stream caps) 'unknown))
      (should (eq (che-model-capabilities-tools caps) 'unknown))
      (should (eq (che-model-capabilities-reasoning-replay caps)
                  'unknown)))))

(ert-deftest che-model-capabilities-rejects-unknown-registration-fields ()
  "Capability declarations cannot silently lose unknown fields."
  (test-che-model-capabilities--isolated
    (should-error
     (che-model-capabilities-register
      'caps-unknown "m" '(:invented t) 'static))))

(ert-deftest che-model-capabilities-resolve-reasoning-replay-mode ()
  "A model-specific continuation mode overlays the provider default."
  (test-che-model-capabilities--isolated
    (che-llm-register-provider
     'caps-replay :model "m"
     :capabilities '(:reasoning t :reasoning-replay tool-calls)
     :model-capabilities
     '(("m" . (:reasoning-replay all-assistant))))
    (let ((caps (che-model-capabilities-resolve 'caps-replay "m")))
      (should (eq (che-model-capabilities-reasoning-replay caps)
                  'all-assistant)))))

(ert-deftest che-model-capabilities-resolve-source-priority ()
  "User facts outrank discovery, model static facts and fallback facts."
  (test-che-model-capabilities--isolated
    (che-llm-register-provider
     'caps-priority :model "m" :capabilities '(:tools nil))
    (che-model-capabilities-register
     'caps-priority "m" '(:tools t) 'static)
    (che-model-capabilities-register
     'caps-priority "m" '(:tools nil) 'discovered)
    (che-model-capabilities-register
     'caps-priority "m" '(:tools t) 'user)
    ;; Provider refreshes must not erase explicit user declarations.
    (che-model-capabilities-register-provider
     'caps-priority '(:model "m" :capabilities (:tools nil)))
    (let ((caps (che-model-capabilities-resolve 'caps-priority "m")))
      (should (eq (che-model-capabilities-tools caps) t))
      (should (eq (che-model-capabilities-source caps) 'user)))))

(ert-deftest che-model-capabilities-reject-known-incompatibilities ()
  "Known unsupported request features fail before transport dispatch."
  (test-che-model-capabilities--isolated
    (che-llm-register-provider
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
       (che-model-capabilities-prepare-options
        'caps-strict "m" options)))))

(ert-deftest che-model-capabilities-reject-unsupported-tuning-controls ()
  "A declared unsupported tuning control fails instead of disappearing."
  (test-che-model-capabilities--isolated
    (che-llm-register-provider
     'caps-options :model "m"
     :capabilities '(:context-window 262144
                     :supported-options (:max-tokens)))
    (should-error
     (che-model-capabilities-prepare-options
      'caps-options "m" '(:temperature 0 :max-tokens 20)))
    (should-error
     (che-model-capabilities-prepare-options
      'caps-options "m" '(:top-p 0.5 :max-tokens 20)))
    (should-error
     (che-model-capabilities-prepare-options
      'caps-options "m" '(:max-tokens 0)))
    (should-error
     (che-model-capabilities-prepare-options
      'caps-options "m" '(:max-tokens "20")))
    (should (= 20
               (plist-get
                (che-model-capabilities-prepare-options
                 'caps-options "m" '(:max-tokens 20))
                :max-tokens)))))

(ert-deftest che-model-capabilities-apply-exact-fixed-options ()
  "A fixed model value is explicit and a conflicting request is rejected."
  (test-che-model-capabilities--isolated
    (che-llm-register-provider
     'caps-fixed :model "m"
     :capabilities
     '(:context-window 262144
       :supported-options (:temperature :max-tokens)
       :fixed-options (:temperature 1)))
    (let ((prepared
           (che-model-capabilities-prepare-options
            'caps-fixed "m" '(:max-tokens 20))))
      (should (= 1 (plist-get prepared :temperature)))
      (should (= 20 (plist-get prepared :max-tokens))))
    (should (= 1
               (plist-get
                (che-model-capabilities-prepare-options
                 'caps-fixed "m" '(:temperature 1))
                :temperature)))
    (should-error
     (che-model-capabilities-prepare-options
      'caps-fixed "m" '(:temperature 0.7)))))

(ert-deftest che-model-capabilities-validate-exact-reasoning-vocabulary ()
  "Thinking and effort values use the exact model vocabulary and conflicts."
  (test-che-model-capabilities--isolated
    (che-llm-register-provider
     'caps-reasoning :model "m"
     :capabilities
     '(:reasoning t :context-window 262144
       :supported-options (:thinking :reasoning-effort)
       :thinking-options (enabled disabled)
       :reasoning-efforts (low high)
       :incompatible-options
       ((:thinking disabled :reasoning-effort high))))
    (let ((prepared
           (che-model-capabilities-prepare-options
            'caps-reasoning "m" '(:thinking t :reasoning-effort "low"))))
      (should (eq t (plist-get prepared :thinking)))
      (should (equal "low" (plist-get prepared :reasoning-effort))))
    (should-error
     (che-model-capabilities-prepare-options
      'caps-reasoning "m" '(:reasoning-effort medium)))
    (should-error
     (che-model-capabilities-prepare-options
      'caps-reasoning "m" '(:thinking nil :reasoning-effort high)))))

(ert-deftest che-model-capabilities-reject-unknown-reasoning-vocabulary ()
  "Reasoning support alone cannot invent an effort vocabulary."
  (test-che-model-capabilities--isolated
    (che-llm-register-provider
     'caps-unknown-effort :model "m"
     :capabilities
     '(:reasoning t :context-window 262144
       :supported-options (:reasoning-effort)))
    (should-error
     (che-model-capabilities-prepare-options
      'caps-unknown-effort "m" '(:reasoning-effort high)))))

(ert-deftest che-model-capabilities-expose-effective-model-facts ()
  "Effective request facts include exact provenance and applied fixed values."
  (test-che-model-capabilities--isolated
    (che-model-capabilities-register
     'caps-facts "m"
     '(:context-window 200 :max-output-tokens 50
       :supported-options (:temperature :max-tokens)
       :fixed-options (:temperature 1))
     'user 100 200)
    (let* ((facts
            (che-model-capabilities-effective-facts
             'caps-facts "m" '(:context-window 200 :max-tokens 20)))
           (effective (alist-get 'effectiveOptions facts)))
      (should (equal "caps-facts" (alist-get 'provider facts)))
      (should (equal "m" (alist-get 'model facts)))
      (should (equal "user" (alist-get 'source facts)))
      (should (= 200 (alist-get 'contextWindow facts)))
      (should (= 200 (alist-get 'maxContextWindow facts)))
      (should (= 1 (alist-get 'temperature effective)))
      (should (= 20 (alist-get 'max-tokens effective))))))

(ert-deftest che-model-capabilities-defaults-to-high-not-max ()
  "Exact reasoning models receive the configured safe default."
  (test-che-model-capabilities--isolated
    (che-llm-register-provider
     'caps-default-effort :model "m"
     :capabilities
     '(:reasoning t :context-window 262144
       :reasoning-efforts (low high max)
       :supported-options (:reasoning-effort)))
    (let ((prepared
           (che-model-capabilities-prepare-options
            'caps-default-effort "m" nil)))
      (should (eq 'high (plist-get prepared :reasoning-effort)))
      (should-not (eq 'max (plist-get prepared :reasoning-effort))))))

(ert-deftest che-model-capabilities-never-allows-max-as-a-default ()
  "Global and provider defaults cannot silently select maximum effort."
  (test-che-model-capabilities--isolated
    (che-llm-register-provider
     'caps-no-max-default :model "m"
     :capabilities
     '(:reasoning t :context-window 262144
       :reasoning-efforts (low high max)
       :supported-options (:reasoning-effort)))
    (let ((che-model-default-reasoning-effort 'max))
      (should-error
       (che-model-capabilities-prepare-options
        'caps-no-max-default "m" nil)))
    (che-llm-register-provider
     'caps-provider-max :model "m" :reasoning-effort 'max
     :capabilities
     '(:reasoning t :context-window 262144
       :reasoning-efforts (low high max)
       :supported-options (:reasoning-effort)))
    (should-error
     (che-model-capabilities-prepare-options
      'caps-provider-max "m" nil))))

(ert-deftest che-model-capabilities-allows-only-explicit-supported-max ()
  "Maximum effort is opt-in and must belong to the model vocabulary."
  (test-che-model-capabilities--isolated
    (che-llm-register-provider
     'caps-explicit-max :model "m"
     :capabilities
     '(:reasoning t :context-window 262144
       :reasoning-efforts (low high max)
       :supported-options (:reasoning-effort)))
    (should
     (eq 'max
         (plist-get
          (che-model-capabilities-prepare-options
           'caps-explicit-max "m" '(:reasoning-effort max))
          :reasoning-effort)))
    (che-llm-register-provider
     'caps-no-explicit-max :model "m"
     :capabilities
     '(:reasoning t :context-window 262144
       :reasoning-efforts (low high)
       :supported-options (:reasoning-effort)))
    (should-error
     (che-model-capabilities-prepare-options
      'caps-no-explicit-max "m" '(:reasoning-effort max)))))

(ert-deftest che-model-capabilities-validates-256k-and-1m-locally ()
  "Selected context cannot exceed the exact model maximum."
  (test-che-model-capabilities--isolated
    (che-llm-register-provider
     'caps-context :model "small" :models '("small" "large" "future")
     :model-capabilities
     '(("small" . (:context-window 262144))
       ("large" . (:context-window 1048576))
       ("future" . (:context-window 2097152))))
    (should
     (= 262144
        (che-model-capabilities-effective-context-window
         'caps-context "small")))
    (should-error
     (che-model-capabilities-effective-context-window
      'caps-context "small" '(:context-window 1048576)))
    (should
     (= 1048576
        (che-model-capabilities-effective-context-window
         'caps-context "large" '(:context-window 1048576))))
    (should
     (= 2097152
        (che-model-capabilities-effective-context-window
         'caps-context "future" '(:context-window 2097152))))))

(ert-deftest che-model-capabilities-global-context-selects-1m-without-a-size-branch ()
  "The configurable default reaches capable models and rejects smaller ones."
  (test-che-model-capabilities--isolated
    (let ((che-model-default-context-window 1048576))
      (che-llm-register-provider
       'caps-context :model "large" :models '("large" "small")
       :model-capabilities
       '(("large" . (:context-window 1048576))
         ("small" . (:context-window 262144))))
      (should
       (= 1048576
          (che-model-capabilities-effective-context-window
           'caps-context "large")))
      (should-error
       (che-model-capabilities-effective-context-window
        'caps-context "small")))))

(ert-deftest che-model-capabilities-provider-limit-options-are-facts ()
  "A limit written on the registration is a declared fact, not a missing one.

`:max-output-tokens' was already read from the provider config; a
`:context-window' written there was not, so a provider declared that way
resolved an unknown maximum and the exact preflight -- which every request
and every model selection runs -- refused it for a window nobody had failed
to state."
  (test-che-model-capabilities--isolated
   (che-llm-register-provider 'caps-limits :model "m"
                               :context-window 262144
                               :max-output-tokens 32768)
   (let ((caps (che-model-capabilities-resolve 'caps-limits "m")))
     (should (equal 262144 (che-model-capabilities-context-window caps)))
     (should (equal 32768 (che-model-capabilities-max-output-tokens caps))))
   ;; The preflight the selection path runs accepts this provider now, and
   ;; the request receives the declared window.
   (should (che-model-capabilities-validate-configuration 'caps-limits "m"))
   (should (equal 262144
                  (plist-get
                   (che-model-capabilities-prepare-options 'caps-limits "m" nil)
                   :context-window)))))

(ert-deftest che-model-capabilities-recipe-window-outranks-the-option ()
  "A capability recipe states the same limit more precisely, so it wins."
  (test-che-model-capabilities--isolated
   (che-llm-register-provider 'caps-limits-recipe :model "m"
                               :context-window 262144
                               :capabilities '(:context-window 128000))
   (should (equal 128000
                  (che-model-capabilities-context-window
                   (che-model-capabilities-resolve 'caps-limits-recipe "m"))))))

(ert-deftest che-model-capabilities-unknown-window-error-names-the-fix ()
  "The refusal says where the missing fact is written down.

Fail-closed is only useful if the reader can see what closes the gap: a
provider whose window nobody declared cannot be requested, and the message
names the declaration rather than leaving them to look for it."
  (test-che-model-capabilities--isolated
   (che-llm-register-provider 'caps-fix :model "m")
   (let ((error (should-error
                 (che-model-capabilities-effective-context-window
                  'caps-fix "m"))))
     (should (string-match-p ":context-window"
                             (error-message-string error))))))

(ert-deftest che-model-capabilities-rejects-unknown-context-capability ()
  "An undeclared maximum is not treated as an assumed safe window."
  (test-che-model-capabilities--isolated
    (che-llm-register-provider 'caps-no-context :model "m")
    (should-error
     (che-model-capabilities-effective-context-window
      'caps-no-context "m"))))

(ert-deftest che-model-discovery-round-trips-cache ()
  "Discovered model facts survive a cache write and reload."
  (test-che-model-capabilities--isolated
    (let ((file (make-temp-file "che-model-cache-")))
      (unwind-protect
          (let ((che-model-discovery-cache-file file))
            (che-llm-register-provider 'caps-cache :model "static")
            (che-model-discovery-update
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
            (setq che-model-capabilities--registry nil
                  che-model-discovery--cache (make-hash-table :test 'eq)
                  che-model-discovery--loaded nil)
            (che-model-discovery-load-cache)
            (should (equal (che-model-discovery-models 'caps-cache)
                           '("dynamic-model")))
            (should
             (eq t
                 (che-model-capabilities-tools
                  (che-model-capabilities-resolve
                   'caps-cache "dynamic-model"))))
            (let ((caps
                   (che-model-capabilities-resolve
                    'caps-cache "dynamic-model")))
              (should (equal '(enabled disabled)
                             (che-model-capabilities-thinking-options caps)))
              (should (equal '(low high)
                             (che-model-capabilities-reasoning-efforts caps)))
              (should (equal '(:thinking enabled)
                             (che-model-capabilities-fixed-options caps)))
              (should
               (equal '((:thinking disabled :reasoning-effort high))
                      (che-model-capabilities-incompatible-options caps)))))
        (delete-file file)))))

(ert-deftest che-model-discovery-discards-inexact-cache ()
  "A cache outside the current exact contract is discarded."
  (test-che-model-capabilities--isolated
    (let ((file (make-temp-file "che-model-future-")))
      (unwind-protect
          (let ((che-model-discovery-cache-file file)
                (che-model-discovery--loaded nil))
            (with-temp-file file
              (insert "{\"schemaVersion\":999,\"entries\":[]}"))
            (che-model-discovery-load-cache)
            (should che-model-discovery--loaded)
            (should-not (file-exists-p file))
            (should (= (hash-table-count che-model-discovery--cache) 0)))
        (when (file-exists-p file)
          (delete-file file))))))

(ert-deftest che-model-discovery-rejects-unknown-provider-without-interning ()
  "Cache loading never interns an unregistered provider name."
  (test-che-model-capabilities--isolated
    (let* ((name "che-model-cache-never-intern-this-provider")
           (file (make-temp-file "che-model-provider-")))
      (should-not (intern-soft name))
      (unwind-protect
          (let ((che-model-discovery-cache-file file)
                (che-model-discovery--loaded nil))
            (with-temp-file file
              (insert
               (format
                "{\"entries\":[{\"provider\":%S,\"fetchedAt\":1,\"expiresAt\":2,\"models\":[]}]}"
                name)))
            (che-model-discovery-load-cache)
            (should che-model-discovery--loaded)
            (should-not (file-exists-p file))
            (should-not (intern-soft name)))
        (when (file-exists-p file)
          (delete-file file))))))

(ert-deftest che-model-discovery-discards-unknown-capability-fields ()
  "Unknown capability fields invalidate the whole disposable cache."
  (test-che-model-capabilities--isolated
    (let ((file (make-temp-file "che-model-capability-")))
      (unwind-protect
          (let ((che-model-discovery-cache-file file)
                (che-model-discovery--loaded nil))
            (che-llm-register-provider 'caps-strict-cache :model "static")
            (with-temp-file file
              (insert
               "{\"entries\":[{\"provider\":\"caps-strict-cache\",\"fetchedAt\":1,\"expiresAt\":2,\"models\":[{\"id\":\"m\",\"capabilities\":{\"invented\":true}}]}]}"))
            (che-model-discovery-load-cache)
            (should che-model-discovery--loaded)
            (should-not (file-exists-p file))
            (should (= (hash-table-count che-model-discovery--cache) 0)))
        (when (file-exists-p file)
          (delete-file file))))))

(ert-deftest che-model-discovery-uses-provider-hook-and-cache ()
  "Dynamic discovery stores provider results behind the stable API."
  (test-che-model-capabilities--isolated
    (let (answer)
      (che-llm-register-provider
       'caps-discovery :models '("static")
       :discover-models-fn
       (lambda (_provider success _error)
         (funcall success
                  '((:id "live" :capabilities (:reasoning t))) 600)))
      (che-model-discovery-request
       'caps-discovery
       (lambda (models source) (setq answer (list models source))))
      (should (eq (cadr answer) 'discovered))
      (should (equal (plist-get (car (car answer)) :id) "live"))
      (should (equal (che-model-discovery-models 'caps-discovery)
                     '("live"))))))

(provide 'test-che-model-capabilities)
;;; test-che-model-capabilities.el ends here
