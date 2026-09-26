;;; run-repo-map-benchmark.el --- Standalone repository benchmark -*- lexical-binding: t; -*-

;;; Code:

(let* ((root (file-name-directory (directory-file-name
                                   (file-name-directory load-file-name))))
       (project (file-name-directory (directory-file-name root))))
  (load (expand-file-name "che.el" project) nil t))

(let ((result (che-coding-acceptance-benchmark-sync)))
  (princ (json-encode result))
  (terpri)
  (unless (seq-every-p
           (lambda (gate)
             (eq (che-coding-acceptance-gate-status gate) 'passed))
           (che-coding-acceptance-performance-gates result))
    (kill-emacs 1)))

;;; run-repo-map-benchmark.el ends here
