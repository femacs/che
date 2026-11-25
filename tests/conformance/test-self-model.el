;;; test-self-model.el --- Conformance tests for che-self-model -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-types)
(require 'che-kernel)
(require 'che-self-model)
(require 'che-tools)

(ert-deftest che-conformance-self-model-inspect-and-secret-filter ()
  "Inspection returns accurate assembly/module views and strips secrets."
  (let* ((ctx (che-kernel-create-context "self"))
         (reg (che-self-make-registry))
         (sess (che-session-create-record :id "s1" :profile "default" :cwd "."
                                          :approve-mode 'default :takeover-generation 1)))
    (unwind-protect
        (progn
          (should-not che-self-allow-evolve)
          (che-kernel-register
           ctx (list :name 'demo
                     :provides '(demo)
                     :config '(:host "127.0.0.1" :api_key "sk-secret-123" :token "tok")
                     :activate (lambda (_f)
                                 (list (cons 'demo (lambda (&rest _) 'ok))))))
          (che-self-register
           reg
           (che-module-descriptor-create
            :component-id 'demo
            :purpose "Demo component"
            :provides '(demo)
            :actions
            (list
             (che-action-descriptor-create
              :name "demo.act"
              :component-id 'demo
              :description "Mutate state"
              :policy-scope 'default
              :effect-class 'reversible
              :execute-fn (lambda (_c req)
                            (list :ok t :output (list (cons 'seen (plist-get req :target)))))))))
          (let ((asm (che-self-inspect ctx reg 'assembly))
                (mods (che-self-inspect ctx reg 'modules))
                (cap (che-self-inspect ctx reg 'explain_capability
                                       (list :target "demo.act" :session sess))))
            (should (eql (alist-get 'active asm) 1))
            (should (eq (alist-get 'self_evolve_enabled asm) :false))
            (let* ((mvec (alist-get 'modules mods))
                   (m0 (aref mvec 0))
                   (cfg (alist-get 'config m0)))
              (should (equal (plist-get cfg :host) "127.0.0.1"))
              (should-not (plist-member cfg :api_key))
              (should-not (plist-member cfg :token)))
            (should (eq (alist-get 'declared cap) t))
            (should (eq (alist-get 'implemented cap) t))
            (should (eq (alist-get 'bound cap) t))
            (should (eq (alist-get 'healthy cap) t))
            (should (eq (alist-get 'enabled cap) t))))
      (che-kernel-dispose-context ctx))))

(ert-deftest che-conformance-self-model-action-pipeline-and-takeover-fence ()
  "Self-operation executes 7 stages cleanly and fences stale agent generations."
  (let* ((ctx (che-kernel-create-context "act"))
         (reg (che-self-make-registry))
         (sess (che-session-create-record :id "s2" :profile "default" :cwd "."
                                          :approve-mode 'default :takeover-generation 2))
         (counter 0))
    (unwind-protect
        (progn
          (che-self-register
           reg
           (che-module-descriptor-create
            :component-id 'ops
            :actions
            (list
             (che-action-descriptor-create
              :name "ops.bump"
              :component-id 'ops
              :description "Increment counter"
              :policy-scope 'default
              :execute-fn (lambda (_c _req)
                            (setq counter (1+ counter))
                            (list :ok t :output `((count . ,counter))))))))
          ;; Stale agent generation (0 < 2) must fail at authorize stage
          (let ((stale (che-self-operate
                        ctx reg
                        (list :name "ops.bump"
                              :target "counter"
                              :reason "Stale agent call"
                              :actor '(:kind agent :id "loop" :generation 0)
                              :session sess))))
            (should-not (plist-get stale :ok))
            (should (eq (plist-get stale :result-state) 'cancelled_before))
            (should (= counter 0)))
          ;; Current human generation succeeds
          (let ((ok-res (che-self-operate
                         ctx reg
                         (list :name "ops.bump"
                               :target "counter"
                               :reason "Human manual bump"
                               :actor '(:kind human :id "cli" :generation 2)
                               :session sess))))
            (should (plist-get ok-res :ok))
            (should (eq (plist-get ok-res :result-state) 'confirmed_success))
            (should (= counter 1))
            (let ((traces (che-self-inspect ctx reg 'traces '(:limit 5))))
              (should (= (length (alist-get 'traces traces)) 2)))))
      (che-kernel-dispose-context ctx))))

(provide 'test-self-model)
;;; test-self-model.el ends here
