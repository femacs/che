;;; test-markdown.el --- Conformance tests for che-markdown & ANSI backend -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-markdown)

(ert-deftest che-conformance-markdown-nested-fences-and-multi-backticks ()
  "Parser handles 4-backtick nested fences and multi-backtick inline spans."
  (let* ((src (concat
               "Inline ``code with ` tick`` and ``double``.\n\n"
               "````markdown\n"
               "```python\n"
               "print(1)\n"
               "```\n"
               "````\n"))
         (blocks (che-markdown-parse src))
         (codes (che-markdown-extract-code-blocks src)))
    (should (= (length codes) 1))
    (should (equal (plist-get (car codes) :lang) "markdown"))
    (should (string-match-p "```python" (plist-get (car codes) :code)))
    (let ((para (car blocks)))
      (should (eq (plist-get para :kind) 'paragraph))
      (should (cl-some (lambda (n)
                         (and (eq (plist-get n :kind) 'code)
                              (string= (plist-get n :text) "code with ` tick")))
                       (plist-get para :inlines))))))

(ert-deftest che-conformance-markdown-currency-vs-latex-and-callouts ()
  "Distinguishes literal currency ($100) from LaTeX math and parses Callouts."
  (let* ((inlines (che-markdown-parse-inlines "Price $100 or $50, formula $x + y = z$."))
         (math-nodes (cl-remove-if-not (lambda (n) (eq (plist-get n :kind) 'math))
                                       inlines))
         (doc (concat "> [!WARNING]\n"
                      "> Check bounds.\n"))
         (blocks (che-markdown-parse doc))
         (ansi (che-markdown-render-ansi
                "| 项目 | Status |\n| :--- | ---: |\n| 中文测试 | OK |\n")))
    (should (= (length math-nodes) 1))
    (should (string= (plist-get (car math-nodes) :expr) "x + y = z"))
    (should (eq (plist-get (car blocks) :kind) 'callout))
    (should (equal (plist-get (car blocks) :callout) "WARNING"))
    (should (string-match-p "中文测试" ansi))
    (should (string-match-p "┌" ansi))
    (should (string-match-p "┘" ansi))))

(ert-deftest che-conformance-markdown-streaming-prefix-stability ()
  "Streaming boundary detector holds open fences until closed cleanly."
  (let* ((partial "# Title\n\n```elisp\n(defun x () 1)")
         (closed (concat partial "\n```\n\n"))
         (p-partial (che-markdown-stable-prefix-length partial))
         (p-closed (che-markdown-stable-prefix-length closed)))
    (should (< p-partial (length partial)))
    (should (> p-closed p-partial))))

(provide 'test-markdown)
;;; test-markdown.el ends here
