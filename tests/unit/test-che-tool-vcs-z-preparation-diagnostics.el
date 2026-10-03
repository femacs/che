;;; test-che-tool-vcs-z-preparation-diagnostics.el --- Preparation refusals -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'che-tool-pr-state)

(ert-deftest che-pr-state-preparation-refusals-name-safe-causes ()
  "Expose known structural failures without returning arbitrary error text."
  (dolist (case '(("PR state identity or digest changed" . "identity-changed")
                  ("Publication plan identity or digest changed" . "publication-identity-changed")
                  ("Publication HEAD observation differs" . "head-changed")
                  ("Conversation observation absent, stale or foreign" . "conversation-observation-invalid")
                  ("private-credential=fixture-secret" . "unclassified")))
    (let ((checks 0) success refused)
      (cl-letf (((symbol-function 'che-tool-pr-state--plan)
                 (lambda (_call)
                   (if (zerop checks)
                       (progn (cl-incf checks)
                              '((tool . "pr_inspect") (proposal . nil)))
                     (error "%s" (car case)))))
                ((symbol-function 'che-tool-pr--inner) #'identity)
                ((symbol-function 'che-tool-pr-state--observations)
                 (lambda (&rest _) nil))
                ((symbol-function 'che-tool-pr--repository-step)
                 (lambda (&rest _) nil))
                ((symbol-function 'che-tool-pr-state--base)
                 (lambda (_name _args) '((tool . "pr_inspect"))))
                ((symbol-function 'che-tool-vcs-publish--pipeline)
                 (lambda (_plan _steps complete _failure &rest _)
                   (funcall complete nil))))
        (che-tool-pr-state--prepare-async
         nil '(:id "preparation-fixture" :name "pr_inspect" :arguments nil)
         (lambda (_) (setq success t))
         (lambda (reason) (setq refused reason))))
      (should-not success)
      (should (equal refused
                     (format "PR state preparation identity refused [%s]" (cdr case))))
      (should-not (string-match-p "fixture-secret" refused)))))

(ert-deftest che-publication-upstream-exit-one-is-local-absence ()
  (dolist (case '(("observe-upstream-remote" . "local-upstream-remote-absent")
                  ("observe-upstream-ref" . "local-upstream-ref-absent")
                  ("push" . "failed")))
    (should (equal (cdr case)
                   (che-tool-vcs-publish--failure-cause
                    (car case) (che-execution-record-create
                                :status 'failed :attempts '((:exit-code 1)))))))
  (should (equal "failed"
                 (che-tool-vcs-publish--failure-cause
                  "observe-upstream-remote"
                  (che-execution-record-create :status 'failed :attempts '((:exit-code 128))))))
  (should (equal "cancelled"
                 (che-tool-vcs-publish--failure-cause
                  "observe-upstream-remote"
                  (che-execution-record-create :status 'cancelled :attempts '((:exit-code 1)))))))

(ert-deftest che-pr-state-native-missing-upstream-keeps-cause ()
  "A real local config exit must reach the caller without hosting requests."
  (che-publish-test--fixture
    (che-publish-test--git source "config" "--unset-all" "branch.feat/fixture.remote")
    (let (prepared refused handle)
      (unwind-protect
          (progn
            (setq handle
                  (che-tool-pr-state--prepare-async
                   (che-tool-forge-get 'pr_inspect)
                   (che-pr-state-test--call "pr_inspect" seed)
                   (lambda (value) (setq prepared value))
                   (lambda (value) (setq refused value))))
            (let ((deadline (+ (float-time) 5)))
              (while (and (not prepared) (not refused) (< (float-time) deadline))
                (accept-process-output nil 0.01)))
            (should-not prepared)
            (should (equal refused
                           "PR state preparation refused at observe-upstream-remote: local-upstream-remote-absent"))
            (should (= 4 (hash-table-count che-execution--records))))
        (when handle (che-tool-caller-cancel-handle handle))))))

(provide 'test-che-tool-vcs-z-preparation-diagnostics)
;;; test-che-tool-vcs-z-preparation-diagnostics.el ends here
