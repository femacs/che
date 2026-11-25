;;; test-m0-telemetry-logs.el --- Integration tests for telemetry, redaction & rotating logs -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-host)
(require 'che-types)
(require 'che-telemetry)

(ert-deftest che-m0-telemetry-redaction-aggregation-and-query ()
  "Telemetry aggregates tool/step/file metrics and redacts secrets in queryable JSONL logs."
  (let* ((tmp (make-temp-file "che-tel-" t))
         (col (che-telemetry-new-collector "run-1" "sess-1" 1 100000)))
    (unwind-protect
        (progn
          (che-telemetry-log
           "p-tel" 'info 'llm
           (concat "Using Authorization: Bearer " "sk-secret-" "1234567890abcd and "
                   "ghp_" "abcdefghijklmnopqrst")
           (list :root tmp :session-id "sess-1" :run-id "run-1" :duration-ms 42
                 :data '((tool . "read"))))
          (let ((rows (che-telemetry-query "p-tel" '(:level info :category llm :limit 10) tmp)))
            (should (= (length rows) 1))
            (let ((msg (che-types-alist-get (car rows) 'msg)))
              (should (string-match-p "REDACTED" msg))
              (should-not (string-match-p "sk-secret" msg))
              (should-not (string-match-p "ghp_" msg))))
          (che-telemetry-record-step
           col (che-step-metrics-create
                :step 1 :duration-ms 250 :ttft-ms 80 :thinking-ms 60 :thinking-chars 45
                :tool-call-count 1 :tool-kind-count 1
                :usage (che-usage-create :input 1000 :output 150 :cache-read 850 :known-p t)))
          (che-telemetry-record-tool
           col "edit"
           (che-tool-result-create
            :call-id "c1" :name "edit" :ok t :duration-ms 15
            :diff-stats '(:path "foo.el" :op update :added 3 :removed 1)))
          (let ((sum (che-telemetry-finalize col 'done "```elisp\n(+ 1 1)\n```\n")))
            (should (eql (che-types-alist-get sum 'steps) 1))
            (should (eql (che-types-alist-get sum 'tool_call_count) 1))
            (should (eql (che-types-alist-get sum 'cache_hit_pct) 85))
            (should (eql (che-types-alist-get sum 'code_blocks_count) 1))
            (should (= (length (che-types-alist-get sum 'files_changed)) 1))))
      (delete-directory tmp t))))

(provide 'test-m0-telemetry-logs)
;;; test-m0-telemetry-logs.el ends here
