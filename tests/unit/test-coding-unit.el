;;; test-coding-unit.el --- File editing invariants -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-tools)
(require 'che-policy)

(ert-deftest che-coding-anchors-and-diff-boundaries ()
  "A repeated context needs an anchor, EOF marker or line range."
  (let ((apply-text (lambda (text patch)
                      (che-tools-fs--apply-hunks
                       text (plist-get (car (che-patch-parse patch default-directory)) :hunks)))))
    (should-error (funcall apply-text "a\na\n" "*** Update File: f\n@@\n-a\n+b"))
    (should (equal "a\nb\n" (funcall apply-text "a\na\n"
                                     "*** Update File: f\n@@\n-a\n+b\n*** End of File")))
    (should (equal "a\nanchor\n  keep\nb"
                   (funcall apply-text "a\nanchor\n  keep\na"
                            "*** Update File: f\n@@ anchor\n keep\n-a\n+b")))
    (should (equal "++ new\n" (funcall apply-text "-- old\n"
                                        "--- a/f\n+++ b/f\n@@ -1 +1 @@\n--- old\n+++ new")))
    (should-error (funcall apply-text "a\n" "--- a/f\n+++ b/f\n@@ -1,2 +1 @@\n-a\n+b"))
    (should-error (funcall apply-text "a\n" "*** Begin Patch\n*** Delete File: f\n"))))

(ert-deftest che-coding-policy-targets ()
  "Resolve the same paths in policy and execution, including move targets."
  (let* ((root default-directory)
         (args '((cwd . "src") (patch . "*** Update File: name\n*** Move to: .env\n")))
         (req (list :mode 'auto-workspace :tool "apply_patch" :args args :workspace root)))
    (should (equal (che-policy--extract-paths "apply_patch" args root)
                   (list (expand-file-name "src/name" root) (expand-file-name "src/.env" root))))
    (should (eq (plist-get (che-policy-evaluate req) :decision) 'deny))
    (should-error (che-patch-paths (che-patch-parse "*** Delete File: f\n*** Add File: ./f\n+x" root)))))

(ert-deftest che-coding-original-spans-and-counts ()
  "A batch uses original coordinates, including deletions and non-ASCII text."
  (let* ((old "a\r\n中文\r\nb\r\n")
         (new (che-tools-fs--edit-text old '((edits . [((old_string . "a") (new_string . "b"))
                                                        ((old_string . "b") (new_string . "c"))]))))
         (stats (che-tools-fs--diff-stats "f" 'update old new)))
    (should (equal new "b\r\n中文\r\nc\r\n"))
    (should (= (plist-get stats :added) 2))
    (should (= (plist-get stats :removed) 2))
    (should-not (string-search "中文" (plist-get stats :diff)))
    (should-error (che-tools-fs--edit-text "aaa" '((old_string . "aa") (new_string . "x"))))
    (should (equal "b" (che-tools-fs--edit-text
                        "aba" '((old_string . "a") (new_string . "") (replace_all . t)))))))

(ert-deftest che-coding-custom-provider-host ()
  "Providers registered by string and symbol share the same default host."
  (cl-letf (((symbol-function 'auth-source-search) (lambda (&rest _) nil))
            ((symbol-function 'che-config--parse-authinfo) (lambda (hosts) (car hosts))))
    (should (equal "custom" (che-config-resolve-api-key "custom")))
    (should (equal "custom" (che-config-resolve-api-key 'custom)))))

(provide 'test-coding-unit)
;;; test-coding-unit.el ends here
