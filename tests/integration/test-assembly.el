;;; -*- lexical-binding: t; -*-
;;; test-assembly.el --- Declarative assembly and live service routing

(require 'ert)
(require 'che-assembly-core)

(defconst che-test-assembly--contract
  (che-host-json-decode
   (che-host-read-file (expand-file-name "conformance/assembly.json"
                                         (file-name-directory
                                          (directory-file-name (file-name-directory load-file-name)))))))

(defun che-test-assembly--entry (fields)
  (let (result)
    (dolist (pair fields)
      (let ((key (car pair)) (v (cdr pair)))
        (setq result
              (plist-put result (if (eq key 'id) :name (intern (format ":%s" key)))
                         (pcase key
                           ((or 'id 'before 'after) (intern v))
                           ('insert (if (symbolp (caar v))
                                        (che-test-assembly--entry v)
                                      (mapcar #'che-test-assembly--entry v)))
                           (_ v))))))
    result))

(ert-deftest che-assembly-ordered-patches ()
  (dolist (plan (alist-get 'plans che-test-assembly--contract))
    (let* ((entries (mapcar #'che-test-assembly--entry (alist-get 'entries plan)))
           (patches (mapcar #'che-test-assembly--entry (alist-get 'patches plan)))
           (before (copy-tree (cons entries patches))))
      (if (alist-get 'reject plan)
          (should-error (che-kernel-patch-entries entries patches))
        (let ((result (che-kernel-patch-entries entries patches)))
          (should (equal (mapcar (lambda (e) (symbol-name (plist-get e :name))) result)
                         (alist-get 'order plan)))
          (should (equal (plist-get (car result) :config) (alist-get 'config plan)))
          (should (eq (plist-get (car result) :disabled) (alist-get 'disabled plan)))))
      (should (equal before (cons entries patches))))))

(ert-deftest che-assembly-checked-swaps ()
  (let* ((ctx (che-kernel-create-context))
         (plan (alist-get 'service che-test-assembly--contract))
         (provider (che-kernel-register
                    ctx (list :name 'clock :provides '(clock)
                              :activate (lambda (_f)
                                          (list (cons 'clock (lambda (_op)
                                                               (alist-get 'initial plan))))))))
         (reader (che-kernel-register ctx '(:name reader :requires (clock)))))
    (unwind-protect
        (progn
          (dolist (step (alist-get 'steps plan))
            (let* ((value (alist-get 'value step))
                   (result (che-kernel-swap
                            ctx 'clock (lambda (_gen)
                                         (che-port-binding-create
                                          :port 'clock :provider-id 'clock
                                          :healthy-fn (lambda () (list :healthy (> value 0)))
                                          :dispatch-fn (lambda (_op) value))))))
              (should (eq (plist-get result :ok) (not (alist-get 'reject step))))
              (should (equal (plist-get result :generation) (alist-get 'generation step)))
              (should (= (che-kernel-call ctx 'clock 'read) (alist-get 'visible step)))))
          (che-kernel-deactivate provider t)
          (should-not (che-kernel-get-binding ctx 'clock))
          (should (eq 'pending (che-fiber-state reader))))
      (che-kernel-dispose-context ctx))))

(ert-deftest che-assembly-live-loop-services ()
  (let* ((root (make-temp-file "che-live-" t))
         (rt (che-assembly-core-create (list :cwd root :root-dir root)))
         (ctx (plist-get rt :kernel))
         (seen nil) (done nil))
    (unwind-protect
        (progn
          (dolist (name '(rules context llm))
            (let* ((port name)
                   (previous (che-port-binding-dispatch-fn (che-kernel-get-binding ctx port))))
              (should
               (plist-get
                (che-kernel-swap
                 ctx port
                 (lambda (_gen)
                   (che-port-binding-create
                    :port port :provider-id port
                    :dispatch-fn
                    (lambda (op &rest args)
                      (push (cons port op) seen)
                      (if (and (eq port 'llm) (eq op 'stream))
                          (funcall (plist-get (cadr args) :on-done)
                                   (list :text "served" :tool-calls nil
                                         :usage (che-usage-create :input 3 :known-p t)))
                        (apply previous op args))))))
                :ok))))
          (cl-letf (((symbol-function 'che-llm-stream)
                     (lambda (&rest _) (error "Bypassed the active service"))))
            (che-loop-run (list :kernel ctx :cwd root :root-dir root
                                :model "sample" :provider "openai" :prompt "hello"
                                :on-done (lambda (value) (setq done value))))
            (let ((deadline (+ (float-time) 3)))
              (while (and (not done) (< (float-time) deadline))
                (che-host-drain-events 0.01))))
          (should (equal "served" (plist-get done :answer)))
          (dolist (call '((rules . load) (context . build-prefix) (llm . stream)))
            (should (member call seen))))
      (funcall (plist-get rt :dispose))
      (delete-directory root t))))

(defun che-test-assembly--wait (predicate)
  (let ((deadline (+ (float-time) 2)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (che-host-drain-events 0.01)))
  (should (funcall predicate)))

(ert-deftest che-assembly-async-swap-keeps-editor-responsive ()
  (let* ((ctx (che-kernel-create-context))
         (binding (lambda (value)
                    (che-port-binding-create :port 'clock :provider-id 'clock
                                             :dispatch-fn (lambda (_op) value))))
         (started nil) (replies nil) (stops 0) (drained nil)
         (prepare (lambda (_generation reply)
                    (setq started reply)
                    (list :cancel (lambda () (cl-incf stops)))))
         (done (lambda (r) (push r replies))))
    (unwind-protect
        (with-temp-buffer
          (che-kernel-register ctx (list :name 'clock :provides '(clock)
                                         :activate (lambda (_f)
                                                     (list (cons 'clock (funcall binding 1))))))
          (che-kernel-swap-async ctx 'clock prepare done)
          (should-not started)
          (che-test-assembly--wait (lambda () started))
          (let ((buffer (current-buffer)))
            (che-host-timer-after 0 (lambda () (with-current-buffer buffer (insert "输入"))))
            (che-test-assembly--wait (lambda () (equal (buffer-string) "输入"))))
          (should (= 1 (che-kernel-call ctx 'clock 'read)))
          (che-kernel-swap-async
           ctx 'clock (lambda (_gen reply) (funcall reply (funcall binding 3))) done
           (lambda (old) (setq drained (funcall (che-port-binding-dispatch-fn old) 'read))))
          (che-test-assembly--wait (lambda () (and drained replies)))
          (should (= 1 drained))
          (should (plist-get (car replies) :ok))
          (funcall started (funcall binding 2))
          (che-test-assembly--wait (lambda () (= 2 (length replies))))
          (should (eq 'stale (plist-get (car replies) :error)))
          (dolist (reason '(cancelled timeout disposed))
            (setq started nil replies nil)
            (let ((task (che-kernel-swap-async ctx 'clock prepare done nil
                                               (if (eq reason 'timeout) 0.1 5))))
              (che-test-assembly--wait (lambda () started))
              (pcase reason
                ('cancelled (funcall (plist-get task :cancel)))
                ('disposed (che-kernel-dispose-context ctx)))
              (che-test-assembly--wait (lambda () replies))
              (funcall started (funcall binding 5))
              (should (eq (if (eq reason 'disposed) 'cancelled reason)
                          (plist-get (car replies) :error)))
              (should (= 1 (length replies)))
              (unless (eq reason 'disposed) (should (= 3 (che-kernel-call ctx 'clock 'read))))))
          (should (= 4 stops))
          (should-not (che-kernel-context-pending-swaps ctx)))
      (che-kernel-dispose-context ctx))))

;;; test-assembly.el ends here
