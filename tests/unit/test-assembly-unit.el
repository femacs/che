;;; -*- lexical-binding: t; -*-
;;; test-assembly-unit.el --- Scope and assembly failure boundaries

(require 'ert)
(require 'che-kernel)

(ert-deftest che-assembly-reject-before-activation ()
  (let* ((root (che-kernel-create-context))
         (ctx (che-kernel-isolate root "nested"))
         (started nil)
         (first (list :name 'first :requires '(b) :provides '(a)
                      :activate (lambda (_) (setq started t)))))
    (unwind-protect
        (progn
          (che-kernel-register ctx '(:name existing))
          (dolist (bad '((:name other :provides (b) :requires (a))
                         (:name other :provides (a))
                         (:name other :provides (x x))
                         (:name existing)))
            (should-error
             (che-kernel-load-assembly
              ctx (list (list :name 'eager :activate (lambda (_) (setq started t)))
                        first bad)))
            (should-not started)
            (should (= 1 (hash-table-count (che-kernel-context-fibers ctx)))))
          (che-kernel-dispose-context ctx)
          (should-not (che-kernel-context-children root))
          (should-error (che-kernel-register ctx '(:name late)))
          (should-error (che-kernel-isolate ctx "late"))
          (should-error (che-kernel-on ctx 'event #'ignore)))
      (che-kernel-dispose-context root))))

(ert-deftest che-assembly-stale-owner-and-failed-drain ()
  (let* ((ctx (che-kernel-create-context))
         (spec (list :name 'io :provides '(io)
                     :activate (lambda (_) (list (cons 'io #'ignore)))))
         (old (che-kernel-register ctx spec))
         (owner (che-kernel-register ctx spec))
         (prepare (lambda (_) (che-port-binding-create :port 'io :dispatch-fn #'identity))))
    (unwind-protect
        (progn
          (che-kernel-deactivate old t)
          (should (eq (gethash 'io (che-kernel-context-fibers ctx)) owner))
          (should-not (plist-get
                       (che-kernel-swap ctx 'io (lambda (_)
                                                  (che-port-binding-create
                                                   :port 'other :dispatch-fn #'ignore)))
                       :ok))
          (let ((commit (che-kernel-swap ctx 'io prepare (lambda (_) (error "drain failed")))))
            (should (plist-get commit :ok))
            (should (plist-get commit :drain-error))
            (should (eq (plist-get commit :binding) (car (che-fiber-bound-ports owner))))
            (should (eq (che-kernel-call ctx 'io 'ping) 'ping))))
      (che-kernel-dispose-context ctx))))

;;; test-assembly-unit.el ends here
