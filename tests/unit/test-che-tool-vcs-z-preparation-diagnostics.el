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

(provide 'test-che-tool-vcs-z-preparation-diagnostics)
;;; test-che-tool-vcs-z-preparation-diagnostics.el ends here
