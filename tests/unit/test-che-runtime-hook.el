;;; test-che-runtime-hook.el --- Runtime hook declaration tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-runtime-hook)

(defmacro che-runtime-hook-test--isolated (&rest body)
  "Run BODY with isolated runtime hook and event registries."
  `(let ((che-runtime-hook--registry (make-hash-table :test 'eq))
         (che-runtime-hook--blocker-wrappers nil)
         (che-runtime-hook--observer-wrappers nil)
         (che-event-blocker-functions nil)
         (che-event-observer-functions nil)
         (che-extension-trusted-project-roots nil))
     (unwind-protect
         (progn ,@body)
       (dolist (declaration (che-runtime-hook-list))
         (che-runtime-hook-unregister
          (che-runtime-hook-id declaration))))))

(ert-deftest che-runtime-hook-orders-and-filters-observers ()
  "Named hooks run deterministically and only for declared event types."
  (che-runtime-hook-test--isolated
   (let (seen)
     (che-runtime-hook-register
      (che-runtime-hook-create
       :id 'later :phase 'observer :events '(post-tool)
       :priority 20 :handler (lambda (_event) (push 'later seen))))
     (che-runtime-hook-register
      (che-runtime-hook-create
       :id 'earlier :phase 'observer :events '(post-tool)
       :priority 10 :handler (lambda (_event) (push 'earlier seen))))
     (che-event-publish (che-event-create :type 'turn-start))
     (should-not seen)
     (che-event-publish (che-event-create :type 'post-tool))
     (should (equal (nreverse seen) '(earlier later))))))

(ert-deftest che-runtime-hook-blockers-use-the-lifecycle-policy ()
  "Blocker declarations return decisions through the M1 event bus."
  (che-runtime-hook-test--isolated
   (che-runtime-hook-register
    (che-runtime-hook-create
     :id 'deny-write :phase 'blocker :events '(pre-tool)
     :handler (lambda (_event)
                (list :decision 'block :reason "policy"))))
   (let ((outcome
          (che-event-publish (che-event-create :type 'pre-tool))))
     (should-not (che-event-allowed-p outcome))
     (should (equal (plist-get outcome :reason) "policy")))
   (should-error
    (che-runtime-hook-register
     (che-runtime-hook-create
      :id 'invalid :phase 'blocker :events '(post-tool)
      :handler #'ignore)))))

(ert-deftest che-runtime-hook-honors-declaration-timeout ()
  "A hook-local timeout is reported through the lifecycle failure policy."
  (che-runtime-hook-test--isolated
   (let ((che-event-blocker-timeout nil))
     (che-runtime-hook-register
      (che-runtime-hook-create
       :id 'slow :phase 'blocker :events '(pre-tool) :timeout 0.001
       :handler (lambda (_event) (sleep-for 0.02) 'allow)))
     (let ((outcome
            (che-event-publish (che-event-create :type 'pre-tool))))
       (should-not (che-event-allowed-p outcome))
       (should (eq (plist-get outcome :failure) 'timeout))))))

(ert-deftest che-runtime-hook-project-source-requires-trust ()
  "A project hook cannot register outside an explicitly trusted root."
  (che-runtime-hook-test--isolated
   (che-test-with-temp-dir
    (let ((declaration
           (che-runtime-hook-create
            :id 'project-hook :phase 'observer :events '(turn-start)
            :source 'project :project-root temp-dir :handler #'ignore)))
      (should-error (che-runtime-hook-register declaration))
      (let ((che-extension-trusted-project-roots (list temp-dir)))
        (should (eq (che-runtime-hook-id
                     (che-runtime-hook-register declaration))
                    'project-hook)))))))

(ert-deftest che-runtime-hook-owner-removal-is-atomic ()
  "Owners can roll back every declaration they installed."
  (che-runtime-hook-test--isolated
   (dolist (id '(one two))
     (che-runtime-hook-register
      (che-runtime-hook-create
       :id id :phase 'observer :events '(turn-start)
       :owner 'demo :handler #'ignore)))
   (che-runtime-hook-register
    (che-runtime-hook-create
     :id 'other :phase 'observer :events '(turn-start)
     :owner 'elsewhere :handler #'ignore))
   (should (equal (che-runtime-hook-unregister-owner 'demo) '(one two)))
   (should-not (che-runtime-hook-get 'one))
   (should (che-runtime-hook-get 'other))))

(provide 'test-che-runtime-hook)
;;; test-che-runtime-hook.el ends here
