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
(require 'che-host)
(require 'che-llm)
(require 'che-llm-openai)
(require 'che-llm-anthropic)
(require 'che-llm-models)
(require 'che-tools)
(require 'che-tools-fs)
(require 'che-tools-search)
(require 'che-tools-todo)
(require 'che-tools-web)
(require 'che-context-compact)
(require 'che-loop)

(ert-deftest che-p1-unit-model-registry-prefix-and-cost ()
  "Model registry resolves go/ prefixes, versioned names, and fallback pricing."
  (should (= (che-llm-model-context-window "go/deepseek-v4.1-flash") 128000))
  (should (= (che-llm-model-context-window "claude-opus-4-20250514") 200000))
  (should (memq 'vision (che-llm-model-capabilities "gpt-5")))
  (should (string= (che-llm-model-default-effort "claude-opus-4") "high"))
  (let ((c (che-llm-model-cost "deepseek-chat"
                               (che-usage-create :input 1000000 :cache-read 0 :output 1000000 :known-p t))))
    (should (and (numberp c) (> c 1.0) (< c 2.0)))))

(ert-deftest che-p1-unit-current-deepseek-models-and-defaults ()
  "Current DeepSeek model metadata and official provider default."
  (should (= (che-llm-model-context-window "deepseek-flash") 1048576))
  (should (= (che-llm-model-max-output "deepseek-flash") 393216))
  (should (string= (che-llm-model-default-effort "deepseek-flash") "high"))
  (should (memq 'vision (che-llm-model-capabilities "deepseek-flash")))
  (should (= (che-llm-model-context-window "deepseek-v4-pro") 1048576))
  (should (string= (plist-get (che-llm-get-provider "deepseek") :default-model)
                   "deepseek-flash"))
  (should (string= (plist-get (che-llm-get-provider "deepseek-intl") :default-model)
                   "deepseek-flash")))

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
  (let ((d (plist-get (che-tools-fs--diff-stats "f.txt" 'update "a\nb\nc\n" "a\nB\nc\n") :diff)))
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

(ert-deftest che-p1-unit-json-array-todo-custom-baseurl-and-sse-eof ()
  "Protect dogfood fixes: JSON array-of-objects encode, todo write, custom base-url, SSE EOF."
  ;; 1. JSON encode handles decoded arrays of objects without symbolp crash
  (let* ((raw "{\"action\":\"write\",\"items\":[{\"id\":\"1\",\"content\":\"x\",\"status\":\"pending\"}]}")
         (dec (che-host-json-decode raw))
         (enc (che-host-json-encode dec)))
    (should (string-match-p "\"items\":\\[{" enc)))
  ;; 2. todo tool accepts write action with decoded list/vector items
  (let ((res nil))
    (che-tools-todo-run
     "t1" '((action . "write") (items . [((id . "1") (content . "a") (status . "in_progress"))]))
     nil (lambda (r) (setq res r)))
    (should (and res (che-tool-result-ok res)
                 (string-match-p "\\[~\\] a" (che-tool-result-content res)))))
  ;; 3. custom :route-fn preserves caller-supplied :base-url
  (che-llm-register-provider
   "custom-gw-test"
   (list :protocol 'openai
         :base-url "https://gw.example.invalid/v1"
         :default-model "gpt-5"
         :route-fn (lambda (req spec)
                     (list :req req
                           :spec (append (list :base-url (or (plist-get req :base-url)
                                                             (plist-get spec :base-url)))
                                         spec)))))
  (let* ((resolved (che-llm--resolve-spec-and-req
                    (list :provider "custom-gw-test" :model "gpt-5"
                          :base-url "http://127.0.0.1:9999/v1" :api-key "sk-test")))
         (spec (plist-get resolved :spec)))
    (should (string= (plist-get spec :base-url) "http://127.0.0.1:9999/v1")))
  ;; 4. Premature SSE EOF signals network-error for OpenAI and Anthropic
  (let ((o-err nil) (a-err nil))
    (let ((op (che-llm-openai-make-stream-parser
               (list :on-error (lambda (e) (setq o-err e))
                     :on-done (lambda (_r) (error "should not succeed on premature EOF"))))))
      (funcall (plist-get op :feed) "data: {\"choices\":[{\"delta\":{\"content\":\"hi\"}}]}\n\n")
      (funcall (plist-get op :finish)))
    (should (eq (plist-get o-err :type) 'network-error))
    (let ((ap (che-llm-anthropic-make-stream-parser
               (list :on-error (lambda (e) (setq a-err e))
                     :on-done (lambda (_r) (error "should not succeed on premature EOF"))))))
      (funcall (plist-get ap :feed) "data: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"text_delta\",\"text\":\"hi\"}}\n\n")
      (funcall (plist-get ap :finish)))
    (should (eq (plist-get a-err :type) 'network-error))))

(ert-deftest che-p1-unit-serial-multi-edit-and-glob-subpath ()
  "20 serial edits run in O(1) stack with zero duplicate calls; glob matches subpaths."
  (let* ((dir (make-temp-file "che-p1-dogfood-" t))
         (target (expand-file-name "lines.txt" dir))
         (orig-lines (cl-loop for i from 1 to 20 collect (format "L%02d" i)))
         (edit-tcs (cl-loop for i from 1 to 20
                            collect (che-tool-call-create
                                     :id (format "tc-%02d" i)
                                     :name "edit"
                                     :arguments (list (cons 'path target)
                                                      (cons 'old_string (format "L%02d" i))
                                                      (cons 'new_string (format "DONE%02d" i))))))
         (llm-step 0)
         (done-res nil))
    (unwind-protect
        (progn
          ;; 1. 20 serial edits in one LLM turn
          (che-host-write-file target (concat (mapconcat #'identity orig-lines "\n") "\n"))
          (let ((reg (che-tools-default-registry)))
            (cl-letf (((symbol-function 'che-llm-stream)
                       (lambda (_req cbs)
                         (setq llm-step (1+ llm-step))
                         (let ((on-done (plist-get cbs :on-done)))
                           (if (= llm-step 1)
                               (che-host-timer-after
                                0.001
                                (lambda ()
                                  (funcall on-done
                                           (list :text "" :thinking "" :tool-calls edit-tcs
                                                 :usage (che-usage-create :input 10 :output 10 :known-p t)))))
                             (che-host-timer-after
                              0.001
                              (lambda ()
                                (funcall on-done
                                         (list :text "all 20 edited" :thinking "" :tool-calls nil
                                               :usage (che-usage-create :input 10 :output 5 :known-p t))))))))))
              (che-loop-run
               (list :registry reg
                     :cwd dir
                     :provider "openai"
                     :model "gpt-5"
                     :max-steps 8
                     :approve-fn (lambda (_req cb) (funcall cb (list :decision 'allow)))
                     :prompt "apply 20 edits"
                     :on-done (lambda (r) (setq done-res r))))
              (let ((deadline (+ (float-time) 10.0)))
                (while (and (null done-res) (< (float-time) deadline))
                  (che-host-drain-events 0.02)))))
          (should done-res)
          (should (eq (plist-get done-res :status) 'done))
          (let ((summary (plist-get done-res :summary)))
            (should (= (or (che-types-alist-get summary 'steps) 0) 2))
            (should (= (or (che-types-alist-get summary 'tool_call_count) 0) 20)))
          (let ((expected (concat (mapconcat (lambda (i) (format "DONE%02d" i))
                                             (number-sequence 1 20) "\n") "\n")))
            (should (string= (che-host-read-file target) expected)))
          ;; 2. Glob regexp anchors directory prefix while matching root and nested files
          (let ((rx (che-tools-search--glob-to-regexp "docs/**/*.html")))
            (should (string-match-p rx "docs/index.html"))
            (should (string-match-p rx "docs/pages/guide.html"))
            (should-not (string-match-p rx "other/docs/index.html")))
          ;; 3. che-tools-search-glob matches directory-prefixed pattern without leaking other/docs
          (che-host-write-file (expand-file-name "docs/index.html" dir) "<h1>home</h1>")
          (che-host-write-file (expand-file-name "docs/pages/guide.html" dir) "<h1>guide</h1>")
          (che-host-write-file (expand-file-name "other/docs/skip.html" dir) "<h1>skip</h1>")
          (let ((glob-res nil))
            (che-tools-search-glob
             "g1" '((pattern . "docs/**/*.html")) (list :cwd dir)
             (lambda (r) (setq glob-res r)))
            (let ((deadline (+ (float-time) 5.0)))
              (while (and (null glob-res) (< (float-time) deadline))
                (che-host-drain-events 0.02)))
            (should (and glob-res (che-tool-result-ok glob-res)))
            (let ((out (che-tool-result-content glob-res)))
              (should (string-match-p "docs/index\\.html" out))
              (should (string-match-p "docs/pages/guide\\.html" out))
              (should-not (string-match-p "other/docs/skip\\.html" out)))))
      (ignore-errors (delete-directory dir t)))))

(ert-deftest che-p1-unit-json-encode-nested-utf8-multibyte ()
  "Nested che-host-json-encode with CJK UTF-8 always emits multibyte strings safely."
  (let* ((inner (che-host-json-encode '((path . "src/a.eli") (content . "你好，世界"))))
         (outer (che-host-json-encode (list (cons 'arguments inner))))
         (decoded (che-host-json-decode outer)))
    (should (stringp outer))
    (when (fboundp 'multibyte-string-p)
      (should (multibyte-string-p inner))
      (should (multibyte-string-p outer)))
    (should (string= (che-types-alist-get decoded 'arguments) inner))
    ;; Unibyte raw UTF-8 input string on Emacs encodes cleanly without json-value-p error
    (when (and (eq (che-host-kind) 'emacs) (fboundp 'encode-coding-string))
      (let* ((unibyte (encode-coding-string "中文测试" 'utf-8))
             (enc (che-host-json-encode (list (cons 'text unibyte)))))
        (should (string-match-p "中文测试" enc))))))

(provide 'test-p1-unit)
;;; test-p1-unit.el ends here
