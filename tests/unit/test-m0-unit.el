;;; test-m0-unit.el --- Protective unit tests for M0 codecs, policy, patch & TUI -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-host)
(require 'che-types)
(require 'che-llm)
(require 'che-llm-openai)
(require 'che-llm-anthropic)
(require 'che-policy)
(require 'che-tools)
(require 'che-tools-fs)
(require 'che-telemetry)
(require 'che-base-tui)

(ert-deftest che-m0-unit-llm-payload-hygiene-and-routing ()
  "OpenAI/Anthropic payloads omit unset fields and apply provider replay/route rules."
  (let* ((msgs (list (list (cons 'role "user") (cons 'content "hi"))
                     (list (cons 'role "assistant") (cons 'content "ok")
                           (cons 'thinking "internal thought"))))
         (openai-spec (che-llm-get-provider "openai"))
         (deepseek-spec (che-llm-get-provider "deepseek"))
         (req-open (che-llm-openai-build-chat-request
                    (list :model "gpt-4.1" :messages msgs) openai-spec))
         (req-ds (che-llm-openai-build-chat-request
                  (list :model "deepseek-chat" :messages msgs) deepseek-spec))
         (custom-id "test-custom-route")
         (gemini-spec (che-llm-get-provider "gemini")))
    (che-llm-register-provider
     custom-id
     (list :protocol 'openai
           :base-url "https://example.invalid/v1"
           :default-model "m1"
           :route-fn (lambda (req spec)
                       (let* ((model (or (plist-get req :model) ""))
                              (clean (if (string-prefix-p "alt/" model) (substring model 4) model))
                              (proto (if (string-match-p "^claude-" clean) 'anthropic 'openai)))
                         (list :req (plist-put (copy-sequence req) :model clean)
                               :spec (append (list :protocol proto
                                                   :base-url (or (plist-get req :base-url)
                                                                 "https://example.invalid/alt/v1"))
                                             spec))))))
    (let ((routed (che-llm--resolve-spec-and-req
                   (list :provider custom-id :model "alt/claude-sonnet-4"
                         :api-key "k" :cwd "."))))
      ;; Must not emit `"max_tokens":null' or `"temperature":null'
      (should-not (string-match-p "max_tokens" (plist-get req-open :body)))
      (should-not (string-match-p "temperature" (plist-get req-open :body)))
      ;; OpenAI skips reasoning_content replay; DeepSeek preserves it
      (should-not (string-match-p "reasoning_content" (plist-get req-open :body)))
      (should (string-match-p "reasoning_content" (plist-get req-ds :body)))
      ;; Standard Gemini provider registered
      (should gemini-spec)
      (should (string-match-p "generativelanguage\\.googleapis\\.com"
                              (plist-get gemini-spec :base-url)))
      ;; Custom :route-fn discrimination
      (should (eq (plist-get (plist-get routed :spec) :protocol) 'anthropic))
      (should (string-match-p "/alt/v1" (plist-get (plist-get routed :spec) :base-url)))
      (should (equal (plist-get (plist-get routed :req) :model) "claude-sonnet-4")))))

(ert-deftest che-m0-unit-patch-atomicity-and-policy-rules ()
  "Patch failure leaves target files untouched; policy enforces secret, bash, and takeover guards."
  (let* ((tmp (make-temp-file "che-unit-" t))
         (f (expand-file-name "keep.txt" tmp))
         (sess (che-session-create-record :id "s-u" :takeover-generation 5))
         (done nil)
         (res nil))
    (unwind-protect
        (progn
          (che-host-write-file f "original\nline2\n")
          (che-tools-fs-apply-patch
           "p-err"
           `((patch . "*** Begin Patch\n*** Update File: keep.txt\n@@\n-MISSING\n+NEW\n*** End Patch\n"))
           (list :cwd tmp)
           (lambda (r) (setq res r done t)))
          (should done)
          (should-not (che-tool-result-ok res))
          (should (string= (che-host-read-file f) "original\nline2\n"))
          ;; Policy checks
          (should (eq (plist-get (che-policy-evaluate
                                  (list :tool "read" :args '((path . "~/.ssh/id_rsa"))
                                        :mode 'auto-workspace :workspace tmp))
                                 :decision)
                      'deny))
          (should (eq (plist-get (che-policy-evaluate
                                  (list :tool "bash" :args '((command . "git push --force"))
                                        :mode 'full-auto :workspace tmp))
                                 :decision)
                      'ask))
          (should (eq (plist-get (che-policy-evaluate
                                  (list :tool "edit" :args '((path . "x"))
                                        :mode 'full-auto :workspace tmp
                                        :session sess :generation 4))
                                 :decision)
                      'deny)))
      (delete-directory tmp t))))

(ert-deftest che-m0-unit-tui-ansi-escape-stripping ()
  "TUI width calculation ignores OSC 8 and CSI color escapes."
  (should (= (che-base-tui-display-width "\033]8;;https://example.com\007Link\033]8;;\007") 4))
  (should (string= (che-base-tui-truncate-width "你好AB" 4) "你好")))

(ert-deftest che-m0-unit-read-line-count-diff-stats-and-reasoning-replay ()
  "Read omits trailing EOF phantom line; edit feeds telemetry diff_stats; DeepSeek replays reasoning."
  (let* ((tmp (make-temp-file "che-unit-fs-" t))
         (f (expand-file-name "lines.txt" tmp))
         (col (che-telemetry-new-collector "r-u" "s-u" 1))
         (r-read nil)
         (r-edit nil))
    (unwind-protect
        (progn
          (che-host-write-file f "a\nb\nc\n")
          (che-tools-fs-read "c1" '((path . "lines.txt")) (list :cwd tmp) (lambda (r) (setq r-read r)))
          (should (che-tool-result-ok r-read))
          (should (string-match-p "(lines 1-3 of 3)" (che-tool-result-content r-read)))
          (che-tools-fs-edit "c2" '((path . "lines.txt") (old_string . "b") (new_string . "b1\nb2"))
                             (list :cwd tmp) (lambda (r) (setq r-edit r)))
          (should (che-tool-result-ok r-edit))
          (setf (che-tool-result-duration-ms r-edit) 12)
          (che-telemetry-record-tool col "edit" r-edit)
          (let* ((sum (che-telemetry-finalize col 'done "ok"))
                 (files (append (che-types-alist-get sum 'files_changed) nil)))
            (should (= (che-types-alist-get sum 'tool_exec_ms) 12))
            (should (= (length files) 1))
            (should (= (che-types-alist-get (car files) 'added) 2))
            (should (= (che-types-alist-get (car files) 'removed) 1)))
          (let* ((resolved (che-llm--resolve-spec-and-req
                            (list :provider "deepseek" :model "deepseek-reasoner"
                                  :api-key "k" :cwd tmp))))
            (should (string-match-p "api\\.deepseek\\.com" (plist-get (plist-get resolved :spec) :base-url)))
            (should (eq (plist-get (plist-get resolved :spec) :reasoning-replay) 'all-assistant))))
      (delete-directory tmp t))))

(provide 'test-m0-unit)
;;; test-m0-unit.el ends here
