;;; che-self-model-action.el --- Unified 7-stage Action Pipeline & Audit Trace -*- lexical-binding: t; -*-

;;; Commentary:
;; Executes all state-changing self-operations and manual overrides through the
;; deterministic 7-stage pipeline:
;;   prepare -> authorize -> validate -> execute -> reconcile -> finalize -> observe
;; Enforces `takeover-generation' fencing and honest result states.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)
(require 'che-self-model-registry)

(cl-defstruct (che-action-trace (:constructor che-action-trace-create))
  action-id
  trace-id
  parent-id
  ts
  actor               ; plist (:kind 'human|'agent|'bot|'system :id str :generation int)
  action-name
  target
  intent
  policy-decision     ; 'allow | 'ask | 'deny
  stage               ; last reached stage
  result-state        ; 'confirmed_success | 'confirmed_failure | 'partial | 'cancelled_before | 'cancelled_during | 'completed_before_cancel | 'unknown
  cleanup-state       ; 'none | 'clean | 'incomplete
  effect-class
  output
  error-summary)

(defconst che-self--max-traces 200
  "Bounded in-memory ActionTrace retention per registry.")

(defun che-self--redact-string (str)
  "Mask secret tokens inside string STR before storing Audit Traces."
  (let ((s (or str "")))
    (setq s (replace-regexp-in-string (concat "\\b" "sk" "-[A-Za-z0-9_-]\\{6,\\}") "[REDACTED]" s t t))
    (setq s (replace-regexp-in-string (concat "\\b" "ghp" "_[A-Za-z0-9]\\{8,\\}") "[REDACTED]" s t t))
    (setq s (replace-regexp-in-string "\\bBearer [A-Za-z0-9._-]\\{8,\\}" "Bearer [REDACTED]" s t t))
    s))

(defun che-self-record-trace (registry trace)
  "Append TRACE to bounded ring on REGISTRY (secrets excluded)."
  (setf (che-action-trace-target trace) (che-self--redact-string (che-action-trace-target trace))
        (che-action-trace-intent trace) (che-self--redact-string (che-action-trace-intent trace))
        (che-action-trace-output trace) (che-self-sanitize-config (che-action-trace-output trace)))
  (when (stringp (che-action-trace-error-summary trace))
    (setf (che-action-trace-error-summary trace)
          (che-self--redact-string (che-action-trace-error-summary trace))))
  (push trace (che-self-registry-traces registry))
  (when (> (length (che-self-registry-traces registry)) che-self--max-traces)
    (setcdr (nthcdr (1- che-self--max-traces) (che-self-registry-traces registry)) nil))
  trace)

(cl-defun che-self-action-run (ctx registry spec)
  "Run action SPEC through the 7-stage Action Pipeline.
SPEC keys: :name :target :params :reason :actor :session :authorize-fn.
Returns plist with :ok, :result-state, :trace, :output, and :error."
  (let* ((action-name (plist-get spec :name))
         (target (or (plist-get spec :target) "runtime"))
         (params (plist-get spec :params))
         (intent (or (plist-get spec :reason) ""))
         (actor (or (plist-get spec :actor) (list :kind 'system :id "local" :generation 0)))
         (session (plist-get spec :session))
         (auth-fn (plist-get spec :authorize-fn))
         (aid (che-host-uuid "act"))
         (tid (or (plist-get spec :trace-id) aid))
         (trace (che-action-trace-create
                 :action-id aid
                 :trace-id tid
                 :parent-id (plist-get spec :parent-id)
                 :ts (che-host-iso8601)
                 :actor actor
                 :action-name action-name
                 :target target
                 :intent intent
                 :policy-decision 'deny
                 :stage 'prepare
                 :result-state 'confirmed_failure
                 :cleanup-state 'none
                 :effect-class 'reversible))
         (desc (gethash action-name (che-self-registry-actions registry))))
    (condition-case err
        (progn
          ;; 1. PREPARE
          (unless desc
            (setf (che-action-trace-error-summary trace)
                  (format "Unknown action: %s" action-name))
            (che-self-record-trace registry trace)
            (cl-return-from che-self-action-run
              (list :ok nil :result-state 'confirmed_failure
                    :trace trace :error (che-action-trace-error-summary trace))))
          (setf (che-action-trace-effect-class trace)
                (che-action-descriptor-effect-class desc))

          ;; 2. AUTHORIZE (M5 evolve gate + takeover-generation fence + policy)
          (setf (che-action-trace-stage trace) 'authorize)
          (when (and (or (string-prefix-p "self.evolve." (or action-name ""))
                         (string-prefix-p "code.self_modify" (or action-name ""))
                         (eq (che-action-descriptor-effect-class desc) 'self-evolve))
                     (not (plist-get spec :allow-self-evolve)))
            (setf (che-action-trace-policy-decision trace) 'deny
                  (che-action-trace-result-state trace) 'cancelled_before
                  (che-action-trace-error-summary trace)
                  "Self-evolution disabled by default (requires --allow-self-evolve)")
            (che-self-record-trace registry trace)
            (cl-return-from che-self-action-run
              (list :ok nil :result-state 'cancelled_before
                    :trace trace :error (che-action-trace-error-summary trace))))
          (when (and session
                     (eq (plist-get actor :kind) 'agent)
                     (< (or (plist-get actor :generation) 0)
                        (che-session-takeover-generation session)))
            (setf (che-action-trace-policy-decision trace) 'deny
                  (che-action-trace-result-state trace) 'cancelled_before
                  (che-action-trace-error-summary trace)
                  "Stale takeover generation: human took manual control; re-inspect required")
            (che-self-record-trace registry trace)
            (cl-return-from che-self-action-run
              (list :ok nil :result-state 'cancelled_before
                    :trace trace :error (che-action-trace-error-summary trace))))

          (let* ((pol (if auth-fn
                          (funcall auth-fn
                                   (list :kind 'action
                                         :name action-name
                                         :target target
                                         :params params
                                         :scope (che-action-descriptor-policy-scope desc)
                                         :effect-class (che-action-descriptor-effect-class desc)
                                         :actor actor)
                                   session)
                        (list :decision 'allow)))
                 (dec (plist-get pol :decision)))
            (setf (che-action-trace-policy-decision trace) dec)
            (unless (eq dec 'allow)
              (setf (che-action-trace-result-state trace) 'cancelled_before
                    (che-action-trace-error-summary trace)
                    (or (plist-get pol :reason) (format "Action blocked by policy (%s)" dec)))
              (che-self-record-trace registry trace)
              (cl-return-from che-self-action-run
                (list :ok nil :result-state 'cancelled_before
                      :trace trace :error (che-action-trace-error-summary trace)))))

          ;; 3. VALIDATE
          (setf (che-action-trace-stage trace) 'validate)
          (when-let* ((avail-fn (che-action-descriptor-available-fn desc)))
            (let ((avail (funcall avail-fn ctx params)))
              (unless (eq avail t)
                (setf (che-action-trace-result-state trace) 'confirmed_failure
                      (che-action-trace-error-summary trace)
                      (if (stringp avail) avail "Action validation failed"))
                (che-self-record-trace registry trace)
                (cl-return-from che-self-action-run
                  (list :ok nil :result-state 'confirmed_failure
                        :trace trace :error (che-action-trace-error-summary trace))))))

          ;; 4. EXECUTE
          (setf (che-action-trace-stage trace) 'execute)
          (let* ((exec-res (funcall (che-action-descriptor-execute-fn desc)
                                    ctx (list :target target :params params :session session :actor actor)))
                 (rstate (or (and (plistp exec-res) (plist-get exec-res :result-state))
                             (if (and (plistp exec-res) (plist-member exec-res :ok) (not (plist-get exec-res :ok)))
                                 'confirmed_failure
                               'confirmed_success)))
                 (cstate (or (and (plistp exec-res) (plist-get exec-res :cleanup-state)) 'none))
                 (out (if (plistp exec-res)
                          (or (plist-get exec-res :output) exec-res)
                        exec-res)))
            ;; 5. RECONCILE
            (setf (che-action-trace-stage trace) 'reconcile)
            ;; 6. FINALIZE
            (setf (che-action-trace-stage trace) 'finalize)
            (setf (che-action-trace-result-state trace) rstate
                  (che-action-trace-cleanup-state trace) cstate
                  (che-action-trace-output trace) (che-self-sanitize-config out)
                  (che-action-trace-error-summary trace)
                  (and (plistp exec-res) (plist-get exec-res :error)))
            ;; 7. OBSERVE (failure to notify bus never reverses committed result)
            (setf (che-action-trace-stage trace) 'observe)
            (che-self-record-trace registry trace)
            (ignore-errors (che-kernel-emit ctx 'action-executed trace))
            (list :ok (eq rstate 'confirmed_success)
                  :result-state rstate
                  :trace trace
                  :output (che-action-trace-output trace)
                  :error (che-action-trace-error-summary trace))))
      (error
       (setf (che-action-trace-result-state trace) 'confirmed_failure
             (che-action-trace-error-summary trace) (error-message-string err))
       (che-self-record-trace registry trace)
       (list :ok nil :result-state 'confirmed_failure :trace trace
             :error (che-action-trace-error-summary trace))))))

(provide 'che-self-model-action)
;;; che-self-model-action.el ends here
