;;; test-m0-loop-mock-sse.el --- Loop multi-step, parallel reads, SSE retry, exclusion tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-host)
(require 'che-types)
(require 'che-session)
(require 'che-context)
(require 'che-loop)
(require 'che-assembly-core)

(defun che-test--sse-reply (chunks)
  "Format SSE CHUNKS list as complete HTTP/1.1 SSE response."
  (concat "HTTP/1.1 200 OK\r\n"
          "Content-Type: text/event-stream\r\n"
          "Connection: close\r\n\r\n"
          (mapconcat (lambda (d) (format "data: %s\n\n" d)) chunks "")
          "data: [DONE]\n\n"))

(ert-deftest che-m0-loop-mock-sse-parallel-reads-and-context-exclusion ()
  "Runs multi-step loop against local mock OpenAI SSE server, verifying cache stability and exclusion."
  (let* ((tmp (make-temp-file "che-loop-" t))
         (ws (expand-file-name "ws" tmp))
         (rt (che-assembly-core-create (list :profile "test" :cwd ws :root-dir tmp)))
         (req-count 0)
         (seen-bodies nil)
         (srv nil)
         (done nil)
         (final nil))
    (unwind-protect
        (progn
          (make-directory ws t)
          (che-host-write-file (expand-file-name "f1.txt" ws) "ALPHA\n")
          (che-host-write-file (expand-file-name "f2.txt" ws) "BETA\n")
          (setq srv
                (che-host-tcp-listen
                 "127.0.0.1" 0
                 (list
                  :on-data
                  (lambda (conn data)
                    (push data seen-bodies)
                    (setq req-count (1+ req-count))
                    (cond
                     ;; Step 1: force transient 503 ONCE on very first attempt, then recover!
                     ((= req-count 1)
                      (funcall (plist-get conn :send)
                               "HTTP/1.1 503 Service Unavailable\r\nContent-Length: 4\r\nConnection: close\r\n\r\nbusy")
                      (funcall (plist-get conn :close)))
                     ;; Step 1 retry succeeded: return thinking + two parallel reads f1 & f2
                     ((= req-count 2)
                      (funcall
                       (plist-get conn :send)
                       (che-test--sse-reply
                        (list
                         "{\"choices\":[{\"delta\":{\"reasoning_content\":\"checking files\"}}]}"
                         "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"call_1\",\"function\":{\"name\":\"read\",\"arguments\":\"{\\\"path\\\":\\\"f1.txt\\\"}\"}},{\"index\":1,\"id\":\"call_2\",\"function\":{\"name\":\"read\",\"arguments\":\"{\\\"path\\\":\\\"f2.txt\\\"}\"}}]}}]}"
                         "{\"choices\":[{\"finish_reason\":\"tool_calls\"}],\"usage\":{\"prompt_tokens\":100,\"completion_tokens\":20,\"prompt_tokens_details\":{\"cached_tokens\":85}}}")))
                      (funcall (plist-get conn :close)))
                     ;; Drop the connection before headers after the tool calls.
                     ;; Retrying this model request must not repeat either read.
                     ((= req-count 3)
                      (funcall (plist-get conn :close)))
                     ;; Step 2 retry: return final answer.
                     (t
                      (funcall
                       (plist-get conn :send)
                       (che-test--sse-reply
                        (list
                         "{\"choices\":[{\"delta\":{\"content\":\"Read ALPHA and BETA.\"}}]}"
                         "{\"choices\":[{\"finish_reason\":\"stop\"}],\"usage\":{\"prompt_tokens\":120,\"completion_tokens\":10,\"prompt_tokens_details\":{\"cached_tokens\":105}}}")))
                      (funcall (plist-get conn :close))))))))
          (let* ((port (plist-get srv :port))
                 (sess (che-session-create :profile "test" :cwd ws :root-dir tmp
                                           :provider 'openai :model "mock-model"
                                           :approve-mode 'auto-workspace)))
            ;; Turn 1
            (che-loop-run
             (list :kernel (plist-get rt :kernel)
                   :self-registry (plist-get rt :self-registry)
                   :session sess
                   :prompt "Read f1 and f2."
                   :provider "openai"
                   :model "mock-model"
                   :api-key "test-key"
                   :base-url (format "http://127.0.0.1:%d/v1" port)
                   :profile "test"
                   :cwd ws
                   :on-done (lambda (r) (setq final r done t))))
            (let ((deadline (+ (float-time) 12.0)))
              (while (and (not done) (< (float-time) deadline))
                (che-host-drain-events 0.02)))
            (should done)
            (should (eq (plist-get final :status) 'done))
            (should (= req-count 4))
            (should (string-match-p "ALPHA and BETA" (plist-get final :answer)))
            (let ((sum (plist-get final :summary)))
              (should (eql (che-types-alist-get sum 'steps) 2))
              (should (eql (che-types-alist-get sum 'tool_call_count) 2))
              (should (> (che-types-alist-get sum 'thinking_chars) 0)))
            ;; Strict exclusion check: assembling messages for Turn 2 must NOT contain run_summary!
            (let* ((msgs (che-context-assemble-messages sess (list :cwd ws :profile "test")))
                   (encoded (format "%S" msgs)))
              (should-not (string-search "run_summary" encoded))
              (should-not (string-search "cache_hit_pct" encoded)))))
      (when srv (funcall (plist-get srv :close)))
      (when-let* ((d (plist-get rt :dispose))) (funcall d))
      (delete-directory tmp t))))

(provide 'test-m0-loop-mock-sse)
;;; test-m0-loop-mock-sse.el ends here
