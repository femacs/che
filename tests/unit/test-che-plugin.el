;;; test-che-plugin.el --- Tests for the plugin host -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-plugin)
(require 'che-plugin-emacs)
(require 'che-tool-forge)

(defvar che-plugin-test-unlisted-loaded nil)

(ert-deftest che-plugin-waits-for-missing-inject ()
  "Test plugins do not start until inject requirements exist."
  (let ((che-plugin--registry (make-hash-table :test 'eq))
        (che-plugin--services (make-hash-table :test 'eq))
        (che-plugin--started nil)
        started)
    (che-plugin-define 'demo
                        :inject '(session)
                        :setup (lambda (_ctx) (setq started t)))
    (should-not (che-plugin-start 'demo))
    (should-not started)
    (che-plugin-provide 'session t)
    (should (che-plugin-start 'demo))
    (should started)
    (che-plugin-stop 'demo)))

(ert-deftest che-plugin-retries-dependents-after-setup-provides-service ()
  "Test services provided during setup activate waiting plugins."
  (let ((che-plugin--registry (make-hash-table :test 'eq))
        (che-plugin--services (make-hash-table :test 'eq))
        (che-plugin--started nil)
        (che-plugin-enabled '(provider consumer))
        consumer-started)
    (che-plugin-define
     'consumer
     :inject '(late-service)
     :setup (lambda (_ctx) (setq consumer-started t)))
    (che-plugin-define
     'provider
     :setup (lambda (_ctx) (che-plugin-provide 'late-service t)))
    (should-not (che-plugin-start 'consumer))
    (should (che-plugin-start 'provider))
    (should consumer-started)
    (should (eq (che-plugin-state (che-plugin-get 'consumer)) 'active))))

(ert-deftest che-plugin-loads-only-explicitly-enabled-user-files ()
  "Test user plugin loading never evaluates unlisted Lisp files."
  (che-test-with-temp-dir
   (let ((che-plugin-directory temp-dir)
         (che-plugin-load-user-directory t)
         (che-plugin-enabled '(allowed))
         (che-plugin--registry (make-hash-table :test 'eq))
         che-plugin-test-unlisted-loaded)
     (with-temp-file (expand-file-name "allowed.el" temp-dir)
       (insert "(che-plugin-define 'allowed :setup (lambda (_ctx) t))\n"))
     (with-temp-file (expand-file-name "unlisted.el" temp-dir)
       (insert "(setq che-plugin-test-unlisted-loaded t)\n"))
     (che-plugin-load-user-files)
     (should (che-plugin-get 'allowed))
     (should-not che-plugin-test-unlisted-loaded))))

(ert-deftest che-plugin-tracks-lifecycle-states ()
  "Test plugin state moves through pending active failed and disposed."
  (let ((che-plugin--registry (make-hash-table :test 'eq))
        (che-plugin--services (make-hash-table :test 'eq))
        (che-plugin--started nil)
        (che-plugin-enabled '(pending-demo)))
    (che-plugin-define 'pending-demo
                        :inject '(missing-service)
                        :setup (lambda (_ctx) t))
    (should-not (che-plugin-start 'pending-demo))
    (should (eq (che-plugin-state (che-plugin-get 'pending-demo)) 'pending))
    (che-plugin-provide 'missing-service t)
    (should (eq (che-plugin-state (che-plugin-get 'pending-demo)) 'active))
    (che-plugin-stop 'pending-demo)
    (should (eq (che-plugin-state (che-plugin-get 'pending-demo)) 'disposed))
    (che-plugin-define 'failed-demo
                        :setup (lambda (_ctx) (error "boom")))
    (should-not (che-plugin-start 'failed-demo))
    (should (eq (che-plugin-state (che-plugin-get 'failed-demo)) 'failed))
    (should (string= (che-plugin-error (che-plugin-get 'failed-demo))
                     "boom"))))

(ert-deftest che-plugin-rolls-back-owned-tools-hooks-and-services ()
  "Test owner-scoped resources are removed on stop."
  (let ((che-plugin--registry (make-hash-table :test 'eq))
        (che-plugin--services (make-hash-table :test 'eq))
        (che-plugin--started nil)
        (che-tool-forge--registry (make-hash-table :test 'eq))
        (che-plugin-post-turn-functions nil)
        called)
    (che-plugin-define
     'owned-demo
     :setup
     (lambda (_ctx)
       (che-plugin-provide 'owned-service t)
       (che-plugin-add-hook
        'che-plugin-post-turn-functions
        (lambda (&rest _args) (setq called t)))
       (che-plugin-register-tool
        (make-che-forged-tool
         :id 'owned-tool
         :name "Owned Tool"
         :description "Owned"
         :language 'elisp
         :compiled-function (lambda (&rest _) "ok")
         :sensitivity 'project
         :effects '(read)
         :is-active t
         :usage-count 0))))
    (should (che-plugin-start 'owned-demo))
    (should (che-plugin-service 'owned-service))
    (should (che-tool-forge-get 'owned-tool))
    (should (eq (che-forged-tool-owner (che-tool-forge-get 'owned-tool))
                'owned-demo))
    (run-hooks 'che-plugin-post-turn-functions)
    (should called)
    (che-plugin-stop 'owned-demo)
    (should-not (che-plugin-service 'owned-service))
    (should-not (che-tool-forge-get 'owned-tool))
    (setq called nil)
    (run-hooks 'che-plugin-post-turn-functions)
    (should-not called)))

(ert-deftest che-plugin-rolls-back-owned-runtime-hooks ()
  "Plugins use the lifecycle declaration API without leaking registrations."
  (let ((che-plugin--registry (make-hash-table :test 'eq))
        (che-plugin--services (make-hash-table :test 'eq))
        (che-plugin--started nil)
        (che-runtime-hook--registry (make-hash-table :test 'eq))
        (che-runtime-hook--observer-wrappers nil)
        (che-runtime-hook--blocker-wrappers nil)
        (che-event-observer-functions nil)
        (che-event-blocker-functions nil)
        called)
    (unwind-protect
        (progn
          (che-plugin-define
           'runtime-owner
           :setup
           (lambda (_ctx)
             (che-plugin-register-runtime-hook
              (che-runtime-hook-create
               :id 'plugin-observer :phase 'observer
               :events '(turn-start)
               :handler (lambda (_event) (setq called t))))))
          (should (che-plugin-start 'runtime-owner))
          (che-event-publish (che-event-create :type 'turn-start))
          (should called)
          (should (eq (che-runtime-hook-owner
                       (che-runtime-hook-get 'plugin-observer))
                      'runtime-owner))
          (che-plugin-stop 'runtime-owner)
          (should-not (che-runtime-hook-get 'plugin-observer)))
      (che-runtime-hook-unregister 'plugin-observer))))

(ert-deftest che-plugin-rolls-back-mixed-resources-chronologically ()
  "Test rollback restores values replaced across resource types."
  (let* ((che-plugin--registry (make-hash-table :test 'eq))
         (che-plugin--services (make-hash-table :test 'eq))
         (che-plugin--started nil)
         (che-tool-forge--registry (make-hash-table :test 'eq))
         (che-plugin-post-turn-functions nil)
         (original-hook (lambda (&rest _) 'original))
         (plugin-hook (lambda (&rest _) 'plugin))
         (original-tool
          (make-che-forged-tool
           :id 'shared-tool
           :name "Original"
           :language 'elisp
           :compiled-function (lambda (&rest _) "original")
           :is-active t
           :usage-count 0)))
    (che-test-register-tool original-tool)
    (puthash 'shared-service 'original che-plugin--services)
    (add-hook 'che-plugin-post-turn-functions original-hook)
    (che-plugin-define
     'mixed-owner
     :setup
     (lambda (_ctx)
       (che-plugin-register-tool
        (make-che-forged-tool
         :id 'shared-tool
         :name "Replacement"
         :language 'elisp
         :sensitivity 'project
         :effects '(read)
         :compiled-function (lambda (&rest _) "replacement")
         :is-active t
         :usage-count 0))
       (che-plugin-provide 'shared-service 'replacement)
       (che-plugin-add-hook
        'che-plugin-post-turn-functions plugin-hook)))
    (should (che-plugin-start 'mixed-owner))
    (should
     (equal (mapcar (lambda (resource) (plist-get resource :type))
                    (che-plugin-owned-resources
                     (che-plugin-get 'mixed-owner)))
            '(hook service tool)))
    (che-plugin-stop 'mixed-owner)
    (should (eq (che-tool-forge-get 'shared-tool) original-tool))
    (should (eq (che-plugin-service 'shared-service) 'original))
    (should (memq original-hook che-plugin-post-turn-functions))
    (should-not (memq plugin-hook che-plugin-post-turn-functions))))

(ert-deftest che-plugin-teardown-errors-still-rollback-resources ()
  "Test teardown failures cannot leak owned resources."
  (let ((che-plugin--registry (make-hash-table :test 'eq))
        (che-plugin--services (make-hash-table :test 'eq))
        (che-plugin--started nil)
        (che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-plugin-define
     'failing-teardown
     :setup
     (lambda (_ctx)
       (che-plugin-provide 'temporary-service t))
     :teardown
     (lambda (_ctx) (error "teardown boom")))
    (should (che-plugin-start 'failing-teardown))
    (che-plugin-stop 'failing-teardown)
    (let ((plugin (che-plugin-get 'failing-teardown)))
      (should (eq (che-plugin-state plugin) 'disposed))
      (should (string-match-p "teardown boom" (che-plugin-error plugin)))
      (should-not (che-plugin-service 'temporary-service)))))

(ert-deftest che-plugin-emacs-reads-buffer-line-range ()
  "Test emacs_read_buffer accepts integer line bounds."
  (with-temp-buffer
    (rename-buffer "che-plugin-emacs-test" t)
    (insert "one\ntwo\nthree\n")
    (let ((text (che-plugin-emacs--read-buffer (buffer-name) 2 2)))
      (should (string-match-p "two" text))
      (should-not (string-match-p "one" text))
      (should-not (string-match-p "three" text)))))

(ert-deftest che-plugin-emacs-lists-live-buffers ()
  "Test emacs_buffers includes the current named buffer."
  (with-temp-buffer
    (rename-buffer "che-plugin-emacs-buffers" t)
    (insert "hello")
    (let ((listing (che-plugin-emacs--buffers)))
      (should (string-match-p "che-plugin-emacs-buffers" listing)))))

(ert-deftest che-plugin-emacs-denies-sensitive-buffers ()
  "Test Emacs buffer tools hard-deny sensitive buffers."
  (with-temp-buffer
    (rename-buffer ".env" t)
    (insert "TOKEN=value")
    (should-error (che-plugin-emacs--read-buffer (buffer-name)))))

(ert-deftest che-plugin-emacs-hides-buffers-outside-project ()
  "Test Emacs buffer listing is scoped to the current project."
  (che-test-with-temp-dir
   (let* ((project-root (expand-file-name "project/" temp-dir))
          (inside-file (expand-file-name "inside.txt" project-root))
          (outside-file (expand-file-name "outside.txt" temp-dir))
          inside-buffer
          outside-buffer)
     (make-directory project-root t)
     (with-temp-file inside-file (insert "inside"))
     (with-temp-file outside-file (insert "outside"))
     (setq inside-buffer (find-file-noselect inside-file))
     (setq outside-buffer (find-file-noselect outside-file))
     (unwind-protect
         (cl-letf (((symbol-function 'che-plugin-emacs--project-root)
                    (lambda () (file-truename project-root))))
           (with-current-buffer inside-buffer
             (let ((listing (che-plugin-emacs--buffers)))
               (should (string-match-p "inside.txt" listing))
               (should-not (string-match-p "outside.txt" listing))))
           (should-error
            (che-plugin-emacs--read-buffer (buffer-name outside-buffer))))
       (when (buffer-live-p inside-buffer)
         (kill-buffer inside-buffer))
       (when (buffer-live-p outside-buffer)
         (kill-buffer outside-buffer))))))

(ert-deftest che-plugin-emacs-requires-approval-for-opted-in-outside-buffers ()
  "Test allow-all buffer access still requires explicit approval."
  (che-test-with-temp-dir
   (let* ((project-root (expand-file-name "project/" temp-dir))
          (outside-file (expand-file-name "outside.txt" temp-dir))
          (che-plugin-emacs-allow-all-buffers t)
          outside-buffer)
     (make-directory project-root t)
     (with-temp-file outside-file (insert "personal"))
     (setq outside-buffer (find-file-noselect outside-file))
     (unwind-protect
         (cl-letf (((symbol-function 'che-plugin-emacs--project-root)
                    (lambda () (file-truename project-root))))
           (should
            (che-plugin-emacs--buffer-call-needs-approval-p
             `(:arguments (("name" . ,(buffer-name outside-buffer)))))))
       (when (buffer-live-p outside-buffer)
         (kill-buffer outside-buffer))))))

(ert-deftest che-plugin-emacs-registers-tools-on-setup ()
  "Test the emacs plugin registers read-only tools."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (che-plugin--services (make-hash-table :test 'eq)))
    (che-plugin-emacs-setup nil)
    (should (che-tool-forge-get 'emacs_buffers))
    (should (che-tool-forge-get 'emacs_read_buffer))
    (should (che-tool-forge-get 'emacs_imenu))
    (should (che-tool-forge-get 'emacs_xref))
    (should (che-tool-forge-get 'emacs_project))
    (che-plugin-emacs-teardown nil)
    (should-not (che-forged-tool-is-active (che-tool-forge-get 'emacs_buffers)))))

(provide 'test-che-plugin)
;;; test-che-plugin.el ends here
