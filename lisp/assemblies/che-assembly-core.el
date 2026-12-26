;;; che-assembly-core.el --- Core L0-L4 component assembly -*- lexical-binding: t; -*-

;;; Commentary:
;; Assembles the core agent kernel with config, session, telemetry, markdown,
;; llm, policy, spill, rules, skills, context, tools, loop, and core
;; self-model descriptors.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)
(require 'che-self-model)
(require 'che-config)
(require 'che-session)
(require 'che-telemetry)
(require 'che-memory)
(require 'che-markdown)
(require 'che-llm)
(require 'che-policy)
(require 'che-spill)
(require 'che-rules)
(require 'che-skills)
(require 'che-context)
(require 'che-tools)
(require 'che-loop)
(require 'che-scheduler)

(defun che-assembly-core-register-self-descriptors (reg profile root-dir)
  "Register built-in self-inspection and self-operation descriptors in REG."
  (che-self-register
   reg
   (che-module-descriptor-create
    :component-id 'core-ops
    :purpose "Built-in core control and telemetry operations."
    :provides '(self-model)
    :actions
    (list
     (che-action-descriptor-create
      :name "config.show"
      :component-id 'config
      :description "Inspect effective redacted configuration for active profile."
      :policy-scope 'readonly
      :effect-class 'reversible
      :manual-cli "che config show"
      :execute-fn (lambda (_ctx _req)
                    (list :ok t
                          :output (che-config-load profile default-directory root-dir))))
     (che-action-descriptor-create
      :name "logs.query"
      :component-id 'telemetry
      :description "Query structured redacted operational telemetry logs."
      :policy-scope 'readonly
      :effect-class 'reversible
      :manual-cli "che logs"
      :execute-fn (lambda (_ctx req)
                    (list :ok t
                          :output (che-telemetry-query
                                   profile (plist-get req :params) root-dir))))
     (che-action-descriptor-create
      :name "session.set_mode"
      :component-id 'policy
      :description "Switch execution approval policy mode on active session."
      :policy-scope 'default
      :effect-class 'reversible
      :manual-cli "che self operate session.set_mode --params '{\"mode\":\"readonly\"}'"
      :execute-fn (lambda (_ctx req)
                    (let* ((sess (plist-get req :session))
                           (params (plist-get req :params))
                           (mode-raw (or (che-types-alist-get params 'mode) "default"))
                           (norm (che-policy-normalize-mode mode-raw)))
                      (unless sess
                        (error "session.set_mode requires an active session"))
                     (let ((prev (che-session-approve-mode sess)))
                        (setf (che-session-approve-mode sess) norm)
                        (che-session-append
                         sess 'mode_change
                         (list (cons 'mode (symbol-name norm))
                               (cons 'previous (symbol-name prev))))
                        (list :ok t
                              :output (list (cons 'previous (symbol-name prev))
                                            (cons 'mode (symbol-name norm))))))))
     (che-action-descriptor-create
      :name "memory.decay"
      :component-id 'memory
      :description "Run decay pruning on ephemeral profile memory."
      :policy-scope 'default
      :effect-class 'reversible
      :manual-cli "che memory decay"
      :execute-fn (lambda (_ctx req)
                    (let* ((params (plist-get req :params))
                           (thresh (che-types-alist-get params 'threshold)))
                      (list :ok t
                            :output (che-memory-decay profile root-dir thresh)))))
     (che-action-descriptor-create
      :name "self.evolve.probe"
      :component-id 'self-model
      :description "Modify engine source files (disabled unless --allow-self-evolve)."
      :policy-scope 'admin
      :effect-class 'self-evolve
      :manual-cli "che self operate self.evolve.probe"
      :execute-fn (lambda (_ctx _req)
                    (list :ok t :output '((evolved . t))))))))
  reg)

(defun che-assembly-core--entries (ctx self-reg profile root-dir)
  "Build the core service declarations without activating plugins."
  (list
   (list :name 'config
         :purpose "Resolve profile and workspace settings."
         :provides '(config)
         :activate (lambda (_f)
                     (list (cons 'config
                                 (lambda (op &rest args)
                                   (pcase op
                                     ('load (apply #'che-config-load args))
                                     ('profile-dir (che-config-profile-dir profile root-dir))
                                     (_ (error "Unknown config op: %S" op))))))))
   (list :name 'session
         :purpose "Persist and branch conversation events."
         :provides '(session)
         :requires '(config)
         :activate (lambda (_f)
                     (list (cons 'session
                                 (lambda (op &rest args)
                                   (pcase op
                                     ('create (apply #'che-session-create args))
                                     ('open (apply #'che-session-open args))
                                     ('append (apply #'che-session-append args))
                                     ('list (apply #'che-session-list args))
                                     (_ (error "Unknown session op: %S" op))))))))
   (list :name 'telemetry
         :purpose "Record run metrics and local logs."
         :provides '(telemetry)
         :requires '(config)
         :activate (lambda (_f)
                     (list (cons 'telemetry
                                 (lambda (op &rest args)
                                   (pcase op
                                     ('log (apply #'che-telemetry-log args))
                                     ('query (apply #'che-telemetry-query args))
                                     (_ (error "Unknown telemetry op: %S" op))))))))
   (list :name 'markdown
         :purpose "Render structured text for client views."
         :provides '(markdown)
         :activate (lambda (_f)
                     (list (cons 'markdown
                                 (lambda (op &rest args)
                                   (pcase op
                                     ('parse (apply #'che-markdown-parse args))
                                     ('render-ansi (apply #'che-markdown-render-ansi args))
                                     (_ (error "Unknown markdown op: %S" op))))))))
   (list :name 'self-model
         :purpose "Inspect live components and mediate controlled actions."
         :provides '(self-model)
         :activate (lambda (_f)
                     (list (cons 'self-model
                                 (lambda (op &rest args)
                                   (pcase op
                                     ('inspect (apply #'che-self-inspect ctx self-reg args))
                                     ('operate (apply #'che-self-operate ctx self-reg args))
                                     (_ (error "Unknown self-model op: %S" op))))))))
   (che-memory-entry profile root-dir)
   (che-llm-entry)
   (che-policy-entry)
   (che-spill-entry)
   (che-rules-entry)
   (che-skills-entry)
   (che-context-entry)
   (che-tools-entry)
   (che-loop-entry)
   (che-scheduler-entry profile root-dir)))

(defun che-assembly-core-create (&optional opts)
  "Instantiate and reconcile a dual-isolated profile runtime from OPTS.
OPTS keys: :profile :cwd :root-dir :approve-mode :parent-kernel
:allow-self-evolve.  Returns runtime plist."
  (let* ((profile (che-config-validate-profile (or (plist-get opts :profile) "default")))
         (cwd (expand-file-name (or (plist-get opts :cwd) default-directory)))
         (root-dir (plist-get opts :root-dir))
         (cfg (che-config-load profile cwd root-dir))
         (own-root-p (null (plist-get opts :parent-kernel)))
         (root-ctx (or (plist-get opts :parent-kernel)
                       (che-kernel-create-context "che-root")))
         (ctx (che-kernel-isolate root-ctx (format "profile-%s" profile)))
         (allow-evolve (and (plist-get opts :allow-self-evolve) t))
         (self-reg (che-self-make-registry)))
    (condition-case err
        (let ((fibers (che-kernel-load-assembly
                       ctx (che-assembly-core--entries ctx self-reg profile root-dir))))
          (dolist (fiber fibers)
            (unless (eq (che-fiber-state fiber) 'active)
              (error "Core service %s is %s: %s" (che-fiber-name fiber)
                     (che-fiber-state fiber) (che-fiber-error fiber))))
          (che-scheduler-register-actions self-reg profile root-dir)
          (che-assembly-core-register-self-descriptors self-reg profile root-dir))
      (error
       (che-kernel-dispose-context (if own-root-p root-ctx ctx))
       (signal (car err) (cdr err))))
    (list :root-kernel root-ctx
          :kernel ctx
          :self-registry self-reg
          :profile profile
          :profile-kind (che-config-profile-kind profile)
          :allow-self-evolve allow-evolve
          :cwd cwd
          :root-dir root-dir
          :config cfg
          :dispose (lambda ()
                     (che-kernel-dispose-context ctx)
                     (when own-root-p
                       (che-kernel-dispose-context root-ctx))))))

(provide 'che-assembly-core)
;;; che-assembly-core.el ends here
