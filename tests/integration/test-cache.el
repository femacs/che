;;; -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-context)
(require 'che-llm)
(require 'che-loop)
(require 'che-session)
(require 'che-telemetry)
(require 'che-tools)

(ert-deftest che-cache-append-only-replay ()
  "Adding a duplicate, large output or another turn must preserve earlier messages."
  (let* ((tmp (make-temp-file "che-prefix-" t))
         (session (che-session-create :profile "test" :root tmp :cwd tmp))
         (opts (list :cwd tmp :profile "test" :mode 'readonly))
         (text (make-string 7000 ?x))
         (raw "{ \"paths\" : [], \"pattern\" : \"needle\" }")
         prev)
    (unwind-protect
        (progn
          (che-session-append session 'user '((text . "inspect")))
          (dolist (item (list (cons "a" text) (cons "b" (make-string 8000 ?y)) (cons "c" text)))
            (let ((tc (che-tool-call-create :name "grep" :id (car item)
                                            :arguments (che-host-json-decode raw)
                                            :raw-arguments raw)))
              (che-session-append session 'assistant
                                  (list (cons 'tool_calls (che-loop--encode-tool-calls (list tc)))))
              (che-session-append session 'tool_result
                                  (list (cons 'call_id (car item)) (cons 'content (cdr item)))))
            (let ((cur (che-context-assemble-messages session opts)))
              (should (equal prev (cl-subseq cur 0 (length prev))))
              (setq prev cur)))
          (should (string-search "repeated from a" (che-types-alist-get (car (last prev)) 'content)))
          (should (equal raw (che-tool-call-raw-arguments
                              (car (che-types-alist-get (nth 2 prev) 'tool-calls)))))
          (che-session-append session 'user '((text . "continue")))
          (let* ((reopened (che-session-open (che-session-dir session) tmp))
                 (msgs (che-context-assemble-messages reopened opts)))
            (should (equal prev (butlast msgs)))
            (should (equal text (che-types-alist-get (che-session-entry-payload
                                                       (nth 7 (che-session-entries reopened))) 'content)))))
      (delete-directory tmp t))))

(ert-deftest che-cache-stream-usage-and-window ()
  (let* ((col (che-telemetry-new-collector "r" "s" 1 2000))
         (chat (che-llm-openai--parse-usage '((prompt_cache_hit_tokens . 800)
                                               (prompt_cache_miss_tokens . 200))))
         (resp (che-llm-openai--parse-usage '((input_tokens . 1200)
                                               (input_tokens_details . ((cached_tokens . 1000)))
                                               (output_tokens_details . ((reasoning_tokens . 10))))))
         (no-cache (che-llm-openai--parse-usage '((prompt_tokens . 100))))
         (zero (che-llm-openai--parse-usage '((prompt_tokens . 100) (prompt_cache_hit_tokens . 0)))))
    (should (= 10 (che-usage-reasoning resp)))
    (should-not (che-types-cache-reported-p no-cache))
    (should (che-types-cache-reported-p zero))
    (dolist (u (list chat resp))
      (che-telemetry-record-step col (che-step-metrics-create :usage u)))
    (let ((sum (che-telemetry-finalize col 'done)))
      (should (= 400 (che-types-alist-get sum 'uncached_input)))
      (should (= 82 (che-types-alist-get sum 'cache_hit_pct)))
      (should (= 60 (che-types-alist-get sum 'context_pct)))
      (should (string-search "last input=1200" (che-telemetry-input-report sum))))
    (che-telemetry-record-step col (che-step-metrics-create :usage no-cache))
    (should (eq :null (che-types-alist-get (che-telemetry-finalize col 'done) 'cache_hit_pct)))))

(ert-deftest che-cache-disjoint-sse-counters ()
  (let* (res (p (che-llm-anthropic-make-stream-parser (list :on-done (lambda (r) (setq res r))))))
    (funcall (plist-get p :feed)
             (concat "data: {\"type\":\"message_start\",\"message\":{\"usage\":{\"input_tokens\":30,\"cache_read_input_tokens\":900,\"cache_creation_input_tokens\":70}}}\n\n"
                     "data: {\"type\":\"message_delta\",\"usage\":{\"input_tokens\":30,\"output_tokens\":9}}\n\n"
                     "data: {\"type\":\"message_delta\",\"usage\":{\"output_tokens\":20}}\n\n"
                     "data: {\"type\":\"message_stop\"}\n\n"))
    (funcall (plist-get p :finish))
    (let ((usage (plist-get res :usage)))
      (should (= 1000 (che-usage-input usage)))
      (should (= 900 (che-usage-cache-read usage)))
      (should (= 70 (che-usage-cache-write usage)))
      (should (= 20 (che-usage-output usage))))))

(ert-deftest che-cache-repeated-failure-and-stale-check ()
  (let* ((seen (make-hash-table :test 'equal))
         (call (che-tool-call-create :name "edit" :arguments '((path . "a"))))
         (col (che-telemetry-new-collector "r" "s" 1))
         (ok (che-tool-result-create :ok t :metadata '((cached . :false))))
         (bad (che-tool-result-create :ok nil :content "missing")))
    (should-not (che-loop--note-failure seen call bad))
    (should (che-loop--note-failure seen call bad))
    (should (string-search "failed 2 times" (che-tool-result-content bad)))
    (che-loop--note-failure seen call ok)
    (should (= 0 (hash-table-count seen)))
    (che-telemetry-record-tool col "git_check" ok)
    (should (string-search "unstaged passed" (che-telemetry-diff-report (che-telemetry-finalize col 'done))))
    (che-telemetry-record-tool col "edit" (che-tool-result-create :ok t :diff-stats '(:path "a")))
    (should-not (che-telemetry-diff-report (che-telemetry-finalize col 'done)))))

(ert-deftest che-cache-narrow-search ()
  "Check both the external search adapter and Lisp fallback."
  (let ((tmp (make-temp-file "che-search-" t))
        (lookup (symbol-function 'che-host-executable-find)))
    (unwind-protect
        (progn
          (che-host-write-file (expand-file-name "one.txt" tmp) "needle\nneedle\n")
          (dolist (fallback '(nil t))
            (let ((deadline (+ (float-time) 5)) result)
              (cl-letf (((symbol-function 'che-host-executable-find)
                         (lambda (bin) (unless fallback (funcall lookup bin)))))
                (che-tools-dispatch
                 (che-tools-default-registry)
                 (che-tool-call-create :id "f" :name "grep"
                                       :arguments '((pattern . "needle") (files_only . t)))
                 (list :cwd tmp) (lambda (r) (setq result r)))
                (while (and (not result) (< (float-time) deadline)) (che-host-drain-events 0.02)))
              (should (che-tool-result-ok result))
              (let ((out (che-tool-result-content result)))
                (should (member out '("./one.txt" "one.txt")))))))
      (delete-directory tmp t))))

(ert-deftest che-cache-compaction-counts-only-new-entries ()
  "An input estimate includes the history before the last model response."
  (let* ((tmp (make-temp-file "che-delta-" t))
         (s (che-session-create :profile "test" :root tmp :cwd tmp)))
    (unwind-protect
        (progn
          (che-session-append s 'user (list (cons 'text (make-string 3000 ?a))))
          (che-session-append s 'assistant '((text . "checking")))
          (che-session-append s 'tool_result '((content . "small")))
          (should-not (che-context-compact-needed-p s 2048 1200))
          (should (che-context-compact-needed-p s 2048 1700)))
      (delete-directory tmp t))))

(ert-deftest che-cache-read-back-preserves-external-changes ()
  "A conflicting write must never produce a successful verification receipt."
  (let* ((tmp (make-temp-file "che-verify-" t))
         (a (expand-file-name "a" tmp))
         (b (expand-file-name "b" tmp))
         (write (symbol-function 'che-host-write-file)))
    (unwind-protect
        (progn
          (che-host-write-file a "old")
          (che-host-write-file b "old")
          (cl-letf (((symbol-function 'che-host-write-file)
                     (lambda (path text &optional mode)
                       (funcall write path text mode)
                       (when (and (equal path b) (equal text "new"))
                         (funcall write a "external")))))
            (should-error
             (che-tools-fs--commit-changes
              (list (list :path a :old "old" :new "new")
                    (list :path b :old "old" :new "new"))
              nil t)))
          (should (equal (che-host-read-file a) "external"))
          (should (equal (che-host-read-file b) "old")))
      (delete-directory tmp t))))
