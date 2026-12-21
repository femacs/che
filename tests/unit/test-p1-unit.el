;;; test-p1-unit.el --- P1 protective unit tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Compact protective unit tests locking down P1 guarantees:
;;   - Model registry prefix fallback & cost pricing
;;   - Calibrated CJK vs ASCII token estimation & active working-set extraction
;;   - FS CRLF helpers, line truncation, and unified diff snippet
;;   - HTML->Markdown conversion & JSON search result parsing

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'che)
(require 'che-types)
(require 'che-llm-models)
(require 'che-tools-fs)
(require 'che-tools-web)
(require 'che-context-compact)

(ert-deftest che-p1-unit-model-registry-prefix-and-cost ()
  "Model registry resolves go/ prefixes, versioned names, and fallback pricing."
  (should (= (che-llm-model-context-window "go/deepseek-v4.1-flash") 128000))
  (should (= (che-llm-model-context-window "claude-opus-4-20250514") 200000))
  (should (memq 'vision (che-llm-model-capabilities "gpt-5")))
  (should (string= (che-llm-model-default-effort "claude-opus-4") "high"))
  (let ((c (che-llm-model-cost "deepseek-chat"
                               (che-usage-create :input 1000000 :cache-read 0 :output 1000000 :known-p t))))
    (should (and (numberp c) (> c 1.0) (< c 2.0)))))

(ert-deftest che-p1-unit-calibrated-tokens-and-working-set ()
  "Calibrated estimator weights CJK denser than ASCII; extracts active files."
  (let ((ascii-tok (che-context-compact--string-tokens (make-string 100 ?a)))
        (cjk-tok (che-context-compact--string-tokens (make-string 100 ?汉))))
    (should (> cjk-tok (* ascii-tok 2))))
  (let* ((e1 (che-session-entry-create
              :id "1" :type 'assistant
              :payload '((tool_calls . [((id . "a") (name . "edit") (arguments . ((path . "x.el"))))]))))
         (e2 (che-session-entry-create
              :id "2" :type 'assistant
              :payload '((tool_calls . [((id . "b") (name . "read") (arguments . ((path . "y.el"))))])))))
    (should (equal (che-context-compact-extract-working-set (list e1 e2)) '("x.el" "y.el")))))

(ert-deftest che-p1-unit-fs-crlf-truncate-and-diff ()
  "FS helpers truncate long lines, detect/restore CRLF, and build unified diff."
  (should (che-tools-fs--crlf-p "a\r\nb\r\n"))
  (should-not (che-tools-fs--crlf-p "a\nb\n"))
  (should (string= (che-tools-fs--restore-eol "a\nb" t) "a\r\nb"))
  (should (string-match-p "line truncated" (che-tools-fs--truncate-line (make-string 2500 ?z))))
  (let ((d (che-tools-fs--unified-diff-snippet "f.txt" "a\nb\nc\n" "a\nB\nc\n")))
    (should (string-match-p "-b" d))
    (should (string-match-p "\\+B" d))))

(ert-deftest che-p1-unit-web-markdown-and-json-results ()
  "Web helpers strip scripts/styles and format JSON search results as Markdown links."
  (let ((md (che-tools-web--html-to-markdown
             "<script>bad()</script><h2>Sub</h2><p><a href=\"https://a.test\">Link</a></p>")))
    (should-not (string-match-p "bad" md))
    (should (string-match-p "## Sub" md))
    (should (string-match-p "\\[Link\\](https://a\\.test)" md)))
  (let ((res (che-tools-web--parse-json-results
              "{\"results\":[{\"title\":\"T\",\"url\":\"https://u.test\",\"snippet\":\"S\"}]}" 1000)))
    (should (string-match-p "\\[T\\](https://u\\.test)" res))))

(ert-deftest che-p1-unit-working-state-todos-and-errors ()
  "Working-state extractor retains files, pending todos, and failed tool errors."
  (let* ((e1 (che-session-entry-create
              :id "1" :type 'todos
              :payload '((items . [((status . "in_progress") (text . "fix-pty"))
                                   ((status . "done") (text . "old"))]))))
         (e2 (che-session-entry-create
              :id "2" :type 'tool_result
              :payload '((name . "edit") (ok . :false) (content . "not found"))))
         (ws (che-context-compact-extract-working-state (list e1 e2))))
    (should (equal (plist-get ws :todos) '("[in_progress] fix-pty")))
    (should (equal (plist-get ws :errors) '("edit: not found")))))

(provide 'test-p1-unit)
;;; test-p1-unit.el ends here
