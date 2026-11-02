;;; test-che-eliscript-dual-host.el --- Dual-language Eliscript + Emacs Lisp integration tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-eliscript)
(require 'che-i18n)
(require 'che-i18n-zh-cn)
(require 'che-align)
(require 'che-search-query)
(require 'che-session-delta)
(require 'che-session-restore-codec)
(require 'che-session-restore-value)
(require 'che-session-publication-capture)
(require 'che-session-publication-json)
(require 'che-mdp)
(require 'che-markdown)
(require 'che-model-capabilities)
(require 'che-model-selection)
(require 'che-model-event)
(require 'che-context-budget)
(require 'che-agent-budget)
(require 'che-agent-failure)
(require 'che-cli)

(ert-deftest che-integration-eliscript-compile-and-worker-differential-oracle ()
  "Compile the 19-module dual-host kernel bundle and verify all 18 Tier-1 `.el' modules on the Eliscript worker match native Emacs."
  (should (che-eliscript-available-p))
  (unwind-protect
      (progn
        (che-eliscript-deaccelerate-core)
        (che-eliscript-reset-counters)
        (let ((bundle (che-eliscript-compile-runtime t)))
          (should (file-regular-p bundle))
          (should (che-eliscript-bundle-up-to-date-p))
          (should (with-temp-buffer
                    (insert-file-contents bundle)
                    (goto-char (point-min))
                    (and (not (search-forward "elisp_source" nil t))
                         (not (search-forward "elisp-source" nil t))
                         (search-forward "rt_defun" nil t)))))
        (che-eliscript-worker-start)
        (should (che-eliscript-worker-live-p))
        (should (eq (che-eliscript-eval "che-eliscript-host-p") t))

        ;; 1 & 2. che-i18n + che-i18n-zh-cn differential check
        (should (equal (che-eliscript-call-worker 'che-i18n-lookup 'status-thinking 'zh-CN)
                       (che-i18n-lookup 'status-thinking 'zh-CN)))
        (should (equal (che-eliscript-call-worker 'che-i18n-resolve-alias "思考")
                       (che-i18n-resolve-alias "思考")))
        (should (equal (che-eliscript-call-worker 'che-i18n-localized-name "read" 'zh-CN)
                       (che-i18n-localized-name "read" 'zh-CN)))

        ;; 3. che-align differential check
        (let ((rows '(("模块" "耗时") ("compiler" "120ms") ("运行时" "8ms"))))
          (should (equal (che-eliscript-call-worker 'che-align-column-widths rows)
                         (che-align-column-widths rows)))
          (should (equal (che-eliscript-call-worker 'che-align-row '("模块" "耗时") '(8 5) '(left right))
                         (che-align-row '("模块" "耗时") '(8 5) '(left right))))
          (should (equal (che-eliscript-call-worker 'che-align-fit-widths '(20 40 30) 50 10 4)
                         (che-align-fit-widths '(20 40 30) 50 10 4)))
          (should (equal (che-eliscript-call-worker 'che-align-truncate "中文表格宽度截断测试" 9)
                         (che-align-truncate "中文表格宽度截断测试" 9))))

        ;; 4. che-search-query differential check
        (let* ((native-q (che-search-query-normalize '("alpha" "中文") "all"))
               (worker-q (che-eliscript-call-worker 'che-search-query-normalize '("alpha" "中文") "all")))
          (should (equal worker-q native-q))
          (should (equal (che-eliscript-call-worker 'che-search-query-span worker-q "prefix alpha middle 中文 suffix")
                         (che-search-query-span native-q "prefix alpha middle 中文 suffix"))))

        ;; 5. che-session-delta differential check
        (let ((prev '(("model" . "claude") ("tokens" . 100) ("tags" . ["a" "b"])))
              (next '(("model" . "claude") ("tokens" . 150) ("tags" . ["a" "b"]))))
          (should (equal (che-eliscript-call-worker 'che-session-delta-build next prev)
                         (che-session-delta-build next prev)))
          (should (equal (che-eliscript-call-worker 'che-session-delta-build prev prev)
                         (che-session-delta-build prev prev))))

        ;; 6 & 7. che-session-restore-codec & che-session-restore-value batch pipeline check
        (should (eq (che-eliscript-call-worker 'che-session-restore-codec-check-json-keys
                                               "{\"a\":1,\"b\":[true,\"x\"]}")
                    t))
        (let* ((sample-records '(((id . "s-01") (turn . 3) (ok . t) (items . ["α" "β"]))
                                 ((id . "s-02") (turn . 4) (ok . :json-false) (items . ["γ"]))))
               (worker-rt (che-eliscript-restore-roundtrip-check sample-records)))
          (should (eq (plist-get worker-rt :verified) t))
          (should (= (plist-get worker-rt :records) 2))
          (should (equal (plist-get worker-rt :values) sample-records))
          (che-eliscript-worker-stop)
          (let ((native-rt (che-eliscript-restore-roundtrip-check sample-records)))
            (should (equal worker-rt native-rt)))
          (che-eliscript-worker-start))

        ;; 8 & 9. che-session-publication-capture & che-session-publication-json batch pipeline check
        (let* ((records '(((id . "sess-9") (count . 42) (active . t) (items . ["x" "中文"]))
                          ((id . "msg-1") (role . "user") (text . "hello"))))
               (worker-jsonl (che-eliscript-publication-encode-records records))
               (worker-ver-ok (che-eliscript-publication-verify-records records worker-jsonl))
               (worker-ver-bad (che-eliscript-publication-verify-records records (concat worker-jsonl "x"))))
          (should (equal (plist-get worker-ver-ok :outcome) 'equal))
          (should (eq (plist-get worker-ver-ok :matches-source) t))
          (should (not (equal (plist-get worker-ver-bad :outcome) 'equal)))
          (che-eliscript-worker-stop)
          (let ((native-jsonl (che-eliscript-publication-encode-records records))
                (native-ver-ok (che-eliscript-publication-verify-records records worker-jsonl)))
            (should (equal worker-jsonl native-jsonl))
            (should (equal worker-ver-ok native-ver-ok)))
          (che-eliscript-worker-start))

        ;; 10. che-mdp differential check
        (let* ((doc "# Session\n- model: claude-opus\n- retries: 3\n- active: true\n- items:\n  | name | score |\n  | --- | --- |\n  | 中文 | 95 |\n  | beta | 88 |\n")
               (native-parsed (che-mdp-parse doc))
               (worker-parsed (che-eliscript-call-worker 'che-mdp-parse doc)))
          (should (equal worker-parsed native-parsed))
          (should (equal (che-eliscript-call-worker 'che-mdp-encode worker-parsed)
                         (che-mdp-encode native-parsed)))
          (should (equal (che-eliscript-call-worker 'che-mdp-encode-tool-result
                                                    '(:status "ok" :count 2 :tags ["a" "b"]))
                         (che-mdp-encode-tool-result '(:status "ok" :count 2 :tags ["a" "b"]))))
          (should (equal (che-eliscript-call-worker 'che-mdp-limited-view "Prose\n| 名称 | 值 |\n| a | 1 |")
                         (che-mdp-limited-view "Prose\n| 名称 | 值 |\n| a | 1 |"))))

        ;; 11. che-markdown differential check
        (let ((md-sample "# 标题\n- 项目 **A**\n- 代码 `(+ 1 2)`\n"))
          (should (equal (substring-no-properties
                          (che-eliscript-call-worker 'che-markdown-render md-sample))
                         (substring-no-properties
                          (che-markdown-render md-sample)))))

        ;; 12 & 13. che-model-capabilities & che-model-selection differential check
        (let* ((cap-plist '(:stream t :tools t :context-window 262144
                            :reasoning-efforts (low medium high)))
               (decoded-wire '(("stream" . t) ("tools" . t)
                               ("context-window" . 262144)
                               ("reasoning-efforts" . ("low" "medium" "high")))))
          (should (equal (che-eliscript-call-worker
                          'che-model-capabilities--values-to-wire cap-plist)
                         (che-model-capabilities--values-to-wire cap-plist)))
          (should (equal (che-eliscript-call-worker
                          'che-model-capabilities--wire-to-values decoded-wire)
                         (che-model-capabilities--wire-to-values decoded-wire))))
        (should (equal (che-eliscript-eval
                        "(let ((tgt (che-model-selection--target-from-alist '((provider . \"anthropic\") (model . \"claude-sonnet-4-6\")))))
                           (list (che-model-target-p tgt)
                                 (che-model-selection--target-to-alist tgt)))")
                       '(t ((provider . "anthropic") (model . "claude-sonnet-4-6")))))

        ;; 14. che-model-event differential check
        (let ((usage-payload '((usage . ((input_tokens . 120)
                                         (output_tokens . 45)
                                         (cache_read_input_tokens . 30))))))
          (should (equal (che-eliscript-call-worker 'che-model-event-normalize-usage usage-payload)
                         (che-model-event-normalize-usage usage-payload))))

        ;; 15. che-context-budget differential check
        (should (equal (che-eliscript-call-worker 'che-context-budget-usable 200000)
                       (che-context-budget-usable 200000)))
        (should (equal (che-eliscript-call-worker 'che-context-allocation-table 100000)
                       (che-context-allocation-table 100000)))

        ;; 16 & 17. che-agent-budget & che-agent-failure differential check
        (should (equal (che-eliscript-call-worker 'che-agent-budget-remaining 20 7)
                       (che-agent-budget-remaining 20 7)))
        (should (equal (che-eliscript-call-worker 'che-agent-budget-exhausted-p 20 20)
                       (che-agent-budget-exhausted-p 20 20)))
        (let ((sample-call '(:name "read" :arguments ((path . "README.md"))))
              (sample-accesses '((:kind file :path "README.md" :mode read))))
          (should (equal (che-eliscript-call-worker
                          'che-agent-failure-call-key sample-call nil sample-accesses)
                         (che-agent-failure-call-key sample-call nil sample-accesses))))

        ;; 18. che-cli differential check
        (let ((argv '("--model" "anthropic/claude-4" "--output-format" "json" "hello" "world")))
          (should (equal (che-eliscript-call-worker 'che-cli-parse argv)
                         (che-cli-parse argv))))

        (should (> (plist-get (che-eliscript-worker-status) :offload-count) 20)))
    (che-eliscript-deaccelerate-core)
    (che-eliscript-worker-stop)))

(ert-deftest che-integration-eliscript-transparent-acceleration-and-fallback ()
  "Verify `che-eliscript-accelerate-core' offloads calls when live and falls back to native Elisp when stopped."
  (unwind-protect
      (progn
        (che-eliscript-deaccelerate-core)
        (che-eliscript-reset-counters)
        (let* ((sample-rows '(("字段" "值") ("status" "正常")))
               (sample-mdp "# Config\n- host: eliscript\n- enabled: true\n")
               (baseline-widths (che-align-column-widths sample-rows))
               (baseline-mdp (che-mdp-parse sample-mdp)))
          (che-eliscript-worker-start)
          (che-eliscript-accelerate-core)
          (should (che-eliscript-accelerated-p))
          (should (che-eliscript-accelerated-p 'che-align-column-widths))
          (should (che-eliscript-accelerated-p 'che-mdp-parse))
          (che-eliscript-reset-counters)

          ;; Live worker: normal Elisp calls transparently offload to the Eliscript worker
          (should (equal (che-align-column-widths sample-rows) baseline-widths))
          (should (equal (che-mdp-parse sample-mdp) baseline-mdp))
          (let ((status (che-eliscript-worker-status)))
            (should (= (plist-get status :offload-count) 2))
            (should (= (plist-get status :fallback-count) 0)))

          ;; Stop worker while keeping acceleration installed: must fall back seamlessly
          (che-eliscript-worker-stop)
          (should-not (che-eliscript-worker-live-p))
          (should (equal (che-align-column-widths sample-rows) baseline-widths))
          (should (equal (che-mdp-parse sample-mdp) baseline-mdp))
          (let ((status (che-eliscript-worker-status)))
            (should (= (plist-get status :offload-count) 2))
            (should (= (plist-get status :fallback-count) 2)))

          ;; Deaccelerate: restores original native functions
          (che-eliscript-deaccelerate-core)
          (should-not (che-eliscript-accelerated-p))
          (should (equal (che-align-column-widths sample-rows) baseline-widths))))
    (che-eliscript-deaccelerate-core)
    (che-eliscript-worker-stop)))

(ert-deftest che-integration-eliscript-full-repository-170-modules-load ()
  "Verify all non-worker `.el' modules in che load cleanly in `eliscript/runtime/lisp'."
  (unwind-protect
      (progn
        (che-eliscript-worker-start)
        (let ((report (che-eliscript-verify-repository-modules)))
          (should (>= (plist-get report :total) 169))
          (should (= (plist-get report :loaded) (plist-get report :total)))
          (should (= (plist-get report :failed) 0))))
    (che-eliscript-worker-stop)))

(provide 'test-che-eliscript-dual-host)
;;; test-che-eliscript-dual-host.el ends here
