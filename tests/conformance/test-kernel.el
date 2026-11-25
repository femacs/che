;;; test-kernel.el --- Conformance tests for che-kernel -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-kernel)

(ert-deftest che-conformance-kernel-context-isolation-and-binding ()
  "Child isolated contexts shadow or add ports without mutating parent bindings."
  (let* ((root (che-kernel-create-context "root"))
         (child (che-kernel-isolate root "child")))
    (unwind-protect
        (progn
          (che-kernel-register
           root (list :name 'svc-a :provides '(a)
                      :activate (lambda (_f)
                                  (list (cons 'a (lambda (op &rest _args)
                                                   (if (eq op 'who) 'root-a 'ok)))))))
          (che-kernel-register
           child (list :name 'svc-b :provides '(b) :requires '(a)
                       :activate (lambda (_f)
                                   (list (cons 'b (lambda (op &rest _args)
                                                    (if (eq op 'call-a)
                                                        (che-kernel-call child 'a 'who)
                                                      'child-b)))))))
          (should (eq (che-kernel-call root 'a 'who) 'root-a))
          (should (eq (che-kernel-call child 'b 'call-a) 'root-a))
          (should-not (che-kernel-get-binding root 'b))
          (should (che-kernel-get-binding child 'b)))
      (che-kernel-dispose-context root))))

(ert-deftest che-conformance-kernel-cycle-detection ()
  "Registering a dependency cycle must error deterministically."
  (let ((ctx (che-kernel-create-context "cycle")))
    (unwind-protect
        (progn
          (che-kernel-register ctx (list :name 'p1 :provides '(x) :requires '(y)))
          (should-error (che-kernel-register ctx (list :name 'p2 :provides '(y) :requires '(x)))))
      (che-kernel-dispose-context ctx))))

(ert-deftest che-conformance-kernel-lifo-effects-and-incomplete-cleanup ()
  "Fiber deactivation releases effects in LIFO order and flags incomplete cleanup."
  (let* ((ctx (che-kernel-create-context "effects"))
         (order nil)
         (fib nil)
         (fib-bad nil))
    (unwind-protect
        (progn
          (setq fib
                (che-kernel-register
                 ctx (list :name 'clean-mod :provides '(clean)
                           :activate (lambda (f)
                                       (che-kernel-effect f "first" (lambda () (push 'first order)))
                                       (che-kernel-effect f "second" (lambda () (push 'second order)))
                                       (list (cons 'clean (lambda (&rest _) t)))))))
          (che-kernel-deactivate fib t)
          ;; LIFO order: second popped first -> push second, then first -> '(first second)
          (should (equal order '(first second)))
          (setq fib-bad
                (che-kernel-register
                 ctx (list :name 'bad-mod :provides '(bad)
                           :activate (lambda (f)
                                       (che-kernel-effect f "stuck" (lambda () :incomplete))
                                       (list (cons 'bad (lambda (&rest _) t)))))))
          (should (eq (che-kernel-deactivate fib-bad nil) 'failed))
          (should (eq (che-fiber-cleanup-state fib-bad) 'incomplete)))
      (che-kernel-dispose-context ctx))))

(ert-deftest che-conformance-kernel-swap-and-rollback ()
  "Successful swap increments generation; failed prepare preserves old binding."
  (let ((ctx (che-kernel-create-context "swap"))
        (drained nil))
    (unwind-protect
        (progn
          (che-kernel-register
           ctx (list :name 'svc :provides '(svc)
                     :activate (lambda (_f)
                                 (list (cons 'svc (lambda (_op) 'v1))))))
          (should (eq (che-kernel-call ctx 'svc 'ping) 'v1))
          ;; Failed prepare preserves v1
          (let ((fail-res (che-kernel-swap
                           ctx 'svc
                           (lambda (_gen) (error "broken candidate"))
                           (lambda (_old) (setq drained t)))))
            (should-not (plist-get fail-res :ok))
            (should-not drained)
            (should (eq (che-kernel-call ctx 'svc 'ping) 'v1)))
          ;; Valid swap transitions cleanly to v2
          (let ((ok-res (che-kernel-swap
                         ctx 'svc
                         (lambda (gen)
                           (che-port-binding-create
                            :port 'svc :provider-id 'svc :transport 'direct
                            :generation gen
                            :dispatch-fn (lambda (_op) 'v2)))
                         (lambda (_old) (setq drained t)))))
            (should (plist-get ok-res :ok))
            (should drained)
            (should (eq (che-kernel-call ctx 'svc 'ping) 'v2))))
      (che-kernel-dispose-context ctx))))

(ert-deftest che-conformance-kernel-bus-and-proxy ()
  "Event emit, bail, waterfall, parallel, and proxy bindings operate cleanly."
  (let ((ctx (che-kernel-create-context "bus"))
        (seen nil))
    (unwind-protect
        (progn
          (che-kernel-on ctx 'ev (lambda (x) (push (cons 'p10 x) seen)) 10)
          (che-kernel-on ctx 'ev (lambda (x) (push (cons 'p1 x) seen)) 1)
          (che-kernel-emit ctx 'ev 42)
          ;; Priority 1 runs first, then priority 10 -> seen is '((p10 . 42) (p1 . 42))
          (should (equal (mapcar #'car (nreverse seen)) '(p1 p10)))
          (che-kernel-on ctx 'sig (lambda (x) (when (> x 5) 'hit)) 1)
          (che-kernel-on ctx 'sig (lambda (_x) 'second) 2)
          (should (eq (che-kernel-bail ctx 'sig 10) 'hit))
          (che-kernel-on ctx 'mw (lambda (p nxt) (funcall nxt (1+ p))) 1)
          (should (eql (che-kernel-waterfall ctx 'mw 5 (lambda (p) (* p 2))) 12))
          (let ((par (che-kernel-parallel ctx 'sig 10)))
            (should (equal (plist-get par :results) '(hit second))))
          ;; Proxy binding
          (let ((proxy (che-kernel-make-proxy-binding
                        'remote 'daemon
                        (lambda (op &rest args) (list 'proxied op args)))))
            (should (eq (che-port-binding-transport proxy) 'loopback-rpc))
            (should (equal (funcall (che-port-binding-dispatch-fn proxy) 'echo "hi")
                           '(proxied echo ("hi"))))))
      (che-kernel-dispose-context ctx))))

(provide 'test-kernel)
;;; test-kernel.el ends here
