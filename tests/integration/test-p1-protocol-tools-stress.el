;;; test-p1-protocol-tools-stress.el --- P1 offline protocol, tools & stress tests -*- lexical-binding: t; -*-

;;; Commentary:
;; 100% offline zero-quota integration acceptance covering:
;;   - Model registry auto-window & cost estimation
;;   - Anthropic cache_control, thinking budget, signature_delta replay, image/base64
;;   - OpenAI Chat/Responses image_url, Responses function_call roundtrip, reasoning_effort
;;   - read truncation & image part, edit CRLF/near-match/diff, apply_patch fallback, write lock
;;   - bash streaming tool_output_delta, background jobs, bash_status/kill, Fiber cleanup
;;   - Pluggable web_search JSON provider & structured HTML->Markdown
;;   - 40-step synthetic refactor + 2 transient HTTP 500 retries + 100K 2-round zero-dup compaction

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'che)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)
(require 'che-session)
(require 'che-llm)
(require 'che-llm-models)
(require 'che-llm-anthropic)
(require 'che-llm-openai)
(require 'che-tools)
(require 'che-tools-fs)
(require 'che-tools-bash)
(require 'che-tools-web)
(require 'che-context)
(require 'che-context-compact)
(require 'che-loop)
(require 'che-assembly-core)

(defun che-p1-test--drain-until (pred &optional timeout-sec)
  "Drain async events until PRED returns non-nil or TIMEOUT-SEC elapses."
  (let ((dl (+ (float-time) (or timeout-sec 8.0))))
    (while (and (not (funcall pred)) (< (float-time) dl))
      (che-host-drain-events 0.02))
    (funcall pred)))

(ert-deftest che-p1-models-anthropic-and-openai-protocols ()
  "Verify model registry, Anthropic caching/thinking/signature/image, and OpenAI Responses roundtrip."
  ;; 1. Model registry + che-llm-model-resolve
  (should (= (che-llm-model-context-window "gpt-4.1") 1047576))
  (should (= (che-llm-model-context-window "openai/gpt-5") 400000))
  (should (= (che-llm-model-context-window "claude-sonnet-4-20250514") 200000))
  (should (= (che-llm-model-context-window "deepseek-v4.1-flash") 128000))
  (should (= (che-llm-model-context-window "unknown-custom-xyz") 128000))
  (let ((r1 (che-llm-model-resolve "gpt-5" "openai"))
        (r2 (che-llm-model-resolve "custom-local-llm" "local")))
    (should (plist-get r1 :known-p))
    (should (= (plist-get r1 :context-window) 400000))
    (should-not (plist-get r2 :known-p))
    (should (= (plist-get r2 :context-window) 128000)))
  (let ((cost (che-llm-model-cost "claude-sonnet-4"
                                  (che-usage-create :input 1000000 :cache-read 500000 :output 100000 :known-p t))))
    (should (and (numberp cost) (> cost 0.0))))

  ;; 2. Anthropic request: cache_control + thinking budget + signature replay + image/base64
  (let* ((img (che-content-part-create :type 'image :mime "image/png" :data "iVBORw0KGgo="))
         (txt (che-content-part-create :type 'text :text "inspect"))
         (tl (che-tool-create :name "read" :description "Read" :parameters-schema '((type . "object"))))
         (msgs (list (list (cons 'role "system") (cons 'content "SYS"))
                     (list (cons 'role "user") (cons 'content "turn1"))
                     (list (cons 'role "assistant") (cons 'content "ok1")
                           (cons 'thinking "plan1") (cons 'thinking-signature "sig-abc-123"))
                     (list (cons 'role "user") (cons 'content (list txt img)))))
         (req-spec (che-llm-anthropic-build-request
                    (list :model "claude-sonnet-4" :messages msgs :tools (list tl)
                          :reasoning-effort "low" :temperature 0.5 :api-key "k")
                    (list :base-url "http://127.0.0.1:1")))
         (body (che-host-json-decode (plist-get req-spec :body))))
    ;; Thinking enabled & temperature omitted
    (should (equal (che-types-alist-get (che-types-alist-get body 'thinking) 'budget_tokens) 4096))
    (should-not (che-types-alist-get body 'temperature))
    ;; System cache_control
    (let ((sys (che-types-alist-get body 'system)))
      (should (and (listp sys)
                   (equal (che-types-alist-get (che-types-alist-get (car sys) 'cache_control) 'type)
                          "ephemeral"))))
    ;; Last tool cache_control
    (let ((tools-v (che-types-alist-get body 'tools)))
      (should (equal (che-types-alist-get (che-types-alist-get (car tools-v) 'cache_control) 'type)
                     "ephemeral")))
    ;; Penultimate user cache_control + assistant thinking signature + image block
    (let* ((ms (che-types-alist-get body 'messages))
           (u0 (nth 0 ms))
           (a0 (nth 1 ms))
           (u1 (nth 2 ms)))
      (should (equal (che-types-alist-get
                      (che-types-alist-get (car (che-types-alist-get u0 'content)) 'cache_control)
                      'type)
                     "ephemeral"))
      (let ((tb (car (che-types-alist-get a0 'content))))
        (should (string= (che-types-alist-get tb 'type) "thinking"))
        (should (string= (che-types-alist-get tb 'signature) "sig-abc-123")))
      (should (cl-some (lambda (b)
                         (and (string= (che-types-alist-get b 'type) "image")
                              (string= (che-types-alist-get (che-types-alist-get b 'source) 'type) "base64")))
                       (che-types-alist-get u1 'content)))))

  ;; Anthropic parallel tool_result merging (no consecutive role:"user" messages)
  (let* ((tc1 (che-tool-call-create :id "t1" :name "read" :arguments '((path . "a"))))
         (tc2 (che-tool-call-create :id "t2" :name "read" :arguments '((path . "b"))))
         (pmsgs (list (list (cons 'role "user") (cons 'content "go"))
                      (list (cons 'role "assistant") (cons 'content "") (cons 'tool-calls (list tc1 tc2)))
                      (list (cons 'role "tool") (cons 'tool-call-id "t1") (cons 'content "r1"))
                      (list (cons 'role "tool") (cons 'tool-call-id "t2") (cons 'content "r2"))))
         (preq (che-llm-anthropic-build-request
                (list :model "claude-sonnet-4" :messages pmsgs :api-key "k")
                (list :base-url "http://127.0.0.1:1")))
         (pbody (che-host-json-decode (plist-get preq :body)))
         (pout (che-types-alist-get pbody 'messages)))
    (should (= (length pout) 3))
    (should (string= (che-types-alist-get (nth 2 pout) 'role) "user"))
    (should (= (length (che-types-alist-get (nth 2 pout) 'content)) 2)))

  ;; Anthropic signature_delta SSE parsing
  (let* ((done-res nil)
         (p (che-llm-anthropic-make-stream-parser (list :on-done (lambda (r) (setq done-res r))))))
    (funcall (plist-get p :feed)
             (concat "data: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"thinking_delta\",\"thinking\":\"hmm\"}}\n\n"
                     "data: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"signature_delta\",\"signature\":\"sig-part1\"}}\n\n"
                     "data: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"signature_delta\",\"signature\":\"-part2\"}}\n\n"
                     "data: {\"type\":\"content_block_delta\",\"index\":1,\"delta\":{\"type\":\"text_delta\",\"text\":\"hi\"}}\n\n"
                     "data: {\"type\":\"message_stop\"}\n\n"))
    (funcall (plist-get p :finish))
    (should (string= (plist-get done-res :thinking-signature) "sig-part1-part2"))
    (should (string= (plist-get done-res :text) "hi")))

  ;; 3. OpenAI Chat & Responses multimodal + tool roundtrip + reasoning_effort
  (let* ((img (che-content-part-create :type 'image :mime "image/png" :data "AAAA"))
         (tc (che-tool-call-create :id "fc_1" :name "read" :arguments '((path . "a.el"))
                                   :raw-arguments "{\"path\":\"a.el\"}"))
         (msgs (list (list (cons 'role "user") (cons 'content (list img)))
                     (list (cons 'role "assistant") (cons 'content "") (cons 'tool-calls (list tc)))
                     (list (cons 'role "tool") (cons 'tool-call-id "fc_1") (cons 'content "contents"))))
         (chat-body (che-host-json-decode
                     (plist-get (che-llm-openai-build-chat-request
                                 (list :model "gpt-5" :messages msgs :reasoning-effort "high" :api-key "k")
                                 (list :base-url "http://127.0.0.1:1"))
                                :body)))
         (resp-body (che-host-json-decode
                     (plist-get (che-llm-openai-build-responses-request
                                 (list :model "gpt-5" :messages msgs :reasoning-effort "high" :api-key "k")
                                 (list :base-url "http://127.0.0.1:1"))
                                :body))))
    (should (string= (che-types-alist-get chat-body 'reasoning_effort) "high"))
    (should (string= (che-types-alist-get (car (che-types-alist-get (car (che-types-alist-get chat-body 'messages)) 'content)) 'type)
                     "image_url"))
    (should (string= (che-types-alist-get (che-types-alist-get resp-body 'reasoning) 'effort) "high"))
    (let ((inp (che-types-alist-get resp-body 'input)))
      (should (string= (che-types-alist-get (car (che-types-alist-get (nth 0 inp) 'content)) 'type) "input_image"))
      (should (string= (che-types-alist-get (nth 1 inp) 'type) "function_call"))
      (should (string= (che-types-alist-get (nth 2 inp) 'type) "function_call_output"))))

  ;; OpenAI Responses SSE function_call + reasoning parsing
  (let* ((done-res nil)
         (p (che-llm-openai-make-stream-parser (list :on-done (lambda (r) (setq done-res r))))))
    (funcall (plist-get p :feed)
             (concat "data: {\"type\":\"response.reasoning_summary_text.delta\",\"delta\":\"think\"}\n\n"
                     "data: {\"type\":\"response.output_item.added\",\"output_index\":0,\"item\":{\"type\":\"function_call\",\"call_id\":\"c99\",\"name\":\"read\"}}\n\n"
                     "data: {\"type\":\"response.function_call_arguments.delta\",\"output_index\":0,\"delta\":\"{\\\"path\\\":\\\"f.el\\\"}\"}\n\n"
                     "data: {\"type\":\"response.completed\",\"response\":{\"usage\":{\"input_tokens\":10,\"output_tokens\":4}}}\n\n"))
    (funcall (plist-get p :finish))
    (should (string= (plist-get done-res :thinking) "think"))
    (should (= (length (plist-get done-res :tool-calls)) 1))
    (should (string= (che-tool-call-id (car (plist-get done-res :tool-calls))) "c99"))
    (should (string= (che-types-alist-get (che-tool-call-arguments (car (plist-get done-res :tool-calls))) 'path) "f.el"))))

(ert-deftest che-p1-fs-bash-and-web-tools ()
  "Verify read truncation/image, edit CRLF/diff/hint, apply_patch fallback, write lock, bash bg, and web."
  (let* ((tmp (make-temp-file "che-p1-tl-" t))
         (reg (che-tools-default-registry))
         (ctx-p (list :cwd tmp))
         (long-f (expand-file-name "long.txt" tmp))
         (img-f (expand-file-name "pixel.png" tmp))
         (crlf-f (expand-file-name "win.txt" tmp))
         (srv nil))
    (unwind-protect
        (progn
          ;; 1. Single-line truncation on 50KB single-line file (>2000 chars)
          (che-host-write-file long-f (concat (make-string 51200 ?x) "\n"))
          (let ((res nil))
            (che-tools-dispatch reg (che-tool-call-create :id "r1" :name "read" :arguments `((path . ,long-f)))
                                ctx-p (lambda (r) (setq res r)))
            (should (che-tool-result-ok res))
            (should (string-match-p "line truncated" (che-tool-result-content res))))

          ;; 2. Image read produces base64 image che-content-part
          (let ((coding-system-for-write 'no-conversion))
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert (unibyte-string #x89 #x50 #x4e #x47 #x0d #x0a #x1a #x0a))
              (write-region (point-min) (point-max) img-f nil 'silent)))
          (let ((res nil))
            (che-tools-dispatch reg (che-tool-call-create :id "ri" :name "read" :arguments `((path . ,img-f)))
                                ctx-p (lambda (r) (setq res r)))
            (should (che-tool-result-ok res))
            (should (cl-some (lambda (p) (eq (che-content-part-type p) 'image))
                             (che-tool-result-parts res))))

          ;; 3. Edit preserves CRLF, emits unified diff, and gives near-match hint on miss
          (let ((coding-system-for-write 'raw-text))
            (with-temp-buffer
              (insert "alpha\r\nbeta line\r\ngamma\r\n")
              (write-region (point-min) (point-max) crlf-f nil 'silent)))
          (let ((miss nil) (ok-res nil))
            (che-tools-dispatch reg (che-tool-call-create :id "em" :name "edit"
                                                          :arguments `((path . ,crlf-f)
                                                                       (old_string . "beta lnie")
                                                                       (new_string . "BETA")))
                                ctx-p (lambda (r) (setq miss r)))
            (should-not (che-tool-result-ok miss))
            (should (string-match-p "Closest match at line 2" (che-tool-result-content miss)))
            (should (string-match-p ">>>    2:" (che-tool-result-content miss)))
            (should (string-match-p "   1: alpha" (che-tool-result-content miss)))
            (should (string-match-p "   3: gamma" (che-tool-result-content miss)))
            (che-tools-dispatch reg (che-tool-call-create :id "eo" :name "edit"
                                                          :arguments `((path . ,crlf-f)
                                                                       (old_string . "beta line")
                                                                       (new_string . "BETA line")))
                                ctx-p (lambda (r) (setq ok-res r)))
            (should (che-tool-result-ok ok-res))
            (should (string-match-p "CRLF preserved" (che-tool-result-content ok-res)))
            (should (string-match-p "@@ " (che-tool-result-content ok-res)))
            (let ((raw (let ((coding-system-for-read 'no-conversion))
                         (with-temp-buffer
                           (set-buffer-multibyte nil)
                           (insert-file-contents-literally crlf-f)
                           (buffer-string)))))
              (should (string-search "BETA line\r\n" raw))))

          ;; 4. apply_patch whitespace-trimmed fallback
          (let ((ws-f (expand-file-name "ws.txt" tmp))
                (pr nil))
            (che-host-write-file ws-f "    hello world\n    end\n")
            (che-tools-dispatch
             reg (che-tool-call-create
                  :id "ap" :name "apply_patch"
                  :arguments `((patch . ,(concat "*** Begin Patch\n*** Update File: ws.txt\n@@\n"
                                                 "-hello world\n+HELLO WORLD\n end\n*** End Patch\n"))))
             ctx-p (lambda (r) (setq pr r)))
            (should (che-tool-result-ok pr))
            (should (string-match-p "HELLO WORLD" (che-host-read-file ws-f))))

          ;; 5. Async concurrent per-path serial write-lock queue (write + edit + apply_patch)
          (let ((lock-f (expand-file-name "lock.txt" tmp))
                (order nil)
                (rel1-fn nil)
                (edit-res nil)
                (patch-res nil))
            (che-host-write-file lock-f "line1\nline2\n")
            (che-tools-fs--with-file-lock
             lock-f
             (lambda (rel1)
               (push 'lock1 order)
               (setq rel1-fn rel1)))
            (che-tools-dispatch
             reg (che-tool-call-create :id "le1" :name "edit"
                                       :arguments `((path . ,lock-f) (old_string . "line1") (new_string . "LINE1")))
             ctx-p (lambda (r) (push 'edit order) (setq edit-res r)))
            (che-tools-dispatch
             reg (che-tool-call-create
                  :id "lp1" :name "apply_patch"
                  :arguments `((patch . ,(concat "*** Begin Patch\n*** Update File: lock.txt\n@@\n"
                                                 " LINE1\n-line2\n+LINE2\n*** End Patch\n"))))
             ctx-p (lambda (r) (push 'patch order) (setq patch-res r)))
            ;; Neither edit nor apply_patch ran before lock1 released
            (should (null edit-res))
            (should (null patch-res))
            (funcall rel1-fn)
            (should (che-tool-result-ok edit-res))
            (should (che-tool-result-ok patch-res))
            (should (equal (nreverse order) '(lock1 edit patch)))
            (should (string-match-p "LINE1\nLINE2" (che-host-read-file lock-f))))

          ;; 6. bash streaming tool_output_delta + background job + bash_status/bash_kill + Fiber cleanup
          (let ((deltas nil)
                (fg-res nil)
                (bg-res nil)
                (st-res nil)
                (k-res nil)
                (ctx-k (che-kernel-create-context "bg-test")))
            (che-tools-dispatch
             reg (che-tool-call-create :id "bf" :name "bash" :arguments '((command . "echo stream_hello")))
             (list :cwd tmp :emit-fn (lambda (ev) (push ev deltas)))
             (lambda (r) (setq fg-res r)))
            (should (che-p1-test--drain-until (lambda () fg-res) 5.0))
            (should (che-tool-result-ok fg-res))
            (should (cl-some (lambda (ev)
                               (and (eq (plist-get ev :type) 'tool_output_delta)
                                    (string-match-p "stream_hello" (or (plist-get ev :text) ""))))
                             deltas))
            ;; Background job + status + kill + Fiber cleanup (0 zombies)
            (let ((fiber (che-kernel-register ctx-k (list :name 'bg :activate (lambda (_f) nil)))))
              (che-kernel-reconcile ctx-k)
              (che-tools-dispatch
               reg (che-tool-call-create :id "bb" :name "bash"
                                         :arguments '((command . "echo bg_started; sleep 30")
                                                      (background . t)))
               (list :cwd tmp :fiber fiber)
               (lambda (r) (setq bg-res r)))
              (should (and bg-res (che-tool-result-ok bg-res)))
              (let ((jid (che-types-alist-get (che-tool-result-metadata bg-res) 'job_id)))
                (should (stringp jid))
                (che-host-drain-events 0.15)
                (che-tools-dispatch reg (che-tool-call-create :id "bs" :name "bash_status"
                                                              :arguments `((job_id . ,jid)))
                                    ctx-p (lambda (r) (setq st-res r)))
                (should (che-tool-result-ok st-res))
                (should (string-match-p "status=running" (che-tool-result-content st-res)))
                (che-tools-dispatch reg (che-tool-call-create :id "bk" :name "bash_kill"
                                                              :arguments `((job_id . ,jid)))
                                    ctx-p (lambda (r) (setq k-res r)))
                (should (che-tool-result-ok k-res))
                (should-not (plist-get (che-tools-bash-job-status jid) :running)))
              ;; Second bg job disposed automatically via kernel context teardown
              (let ((bg2 nil))
                (che-tools-dispatch
                 reg (che-tool-call-create :id "bb2" :name "bash"
                                           :arguments '((command . "sleep 30") (background . t)))
                 (list :cwd tmp :fiber fiber)
                 (lambda (r) (setq bg2 r)))
                (let ((jid2 (che-types-alist-get (che-tool-result-metadata bg2) 'job_id)))
                  (should (plist-get (che-tools-bash-job-status jid2) :running))
                  (che-kernel-dispose-context ctx-k)
                  (should-not (plist-get (che-tools-bash-job-status jid2) :running))))))

          ;; 7. Pluggable web_search JSON provider + structured HTML->Markdown
          (let ((md (che-tools-web--html-to-markdown
                     "<html><nav>skip</nav><h1>Doc</h1><p>Read <a href=\"https://example.com\">here</a></p><ul><li>item</li></ul><pre><code>(x)</code></pre></html>")))
            (should-not (string-match-p "skip" md))
            (should (string-match-p "# Doc" md))
            (should (string-match-p "\\[here\\](https://example\\.com)" md))
            (should (string-match-p "- item" md))
            (should (string-match-p "```" md)))
          (let ((json-body "{\"results\":[{\"title\":\"CH.E\",\"url\":\"https://femacs.github.io/che/\",\"snippet\":\"dual host\"}]}"))
            (setq srv
                  (che-host-tcp-listen
                   "127.0.0.1" 0
                   (list
                    :on-data
                    (lambda (conn _d)
                      (funcall (plist-get conn :send)
                               (concat "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n"
                                       "Content-Length: " (number-to-string (string-bytes json-body))
                                       "\r\nConnection: close\r\n\r\n" json-body))
                      (funcall (plist-get conn :close))))))
            (let ((sres nil))
              (che-tools-dispatch
               reg (che-tool-call-create
                    :id "wj" :name "web_search"
                    :arguments `((query . "che") (provider . "json")
                                 (endpoint . ,(format "http://127.0.0.1:%d/?q=%%s" (plist-get srv :port)))))
               ctx-p (lambda (r) (setq sres r)))
              (should (che-p1-test--drain-until (lambda () sres) 5.0))
              (should (che-tool-result-ok sres))
              (should (string-match-p "\\[CH\\.E\\](https://femacs\\.github\\.io/che/)"
                                      (che-tool-result-content sres))))))
      (when srv (funcall (plist-get srv :close)))
      (delete-directory tmp t))))

(ert-deftest che-p1-stress-40-step-retry-and-100k-zero-dup-compaction ()
  "Offline 40-step refactor with 2 transient HTTP 500 retries + 100K 2-round zero-dup compaction."
  (let* ((tmp (make-temp-file "che-p1-st-" t))
         (ws (expand-file-name "ws" tmp))
         (req-count 0)
         (retries-seen 0)
         (done-res nil)
         (srv nil)
         (conns (make-hash-table :test 'eq))
         (sess nil)
         (rt nil))
    (unwind-protect
        (progn
          (make-directory ws t)
          (setq rt (che-assembly-core-create (list :profile "p1s" :cwd ws :root-dir tmp)))
          (setq sess (che-session-create :profile "p1s" :cwd ws :root tmp :approve-mode 'full-auto))
          ;; Mock OpenAI SSE server:
          ;;   requests 1..38 -> write/read tool calls for 38 files (steps 1..38)
          ;;   requests 10 & 25 (first attempt) -> HTTP 500 transient error (retry test!)
          ;;   request 41 -> final text "refactor_40_done"
          (let ((http-idx 0)
                (injected-500-1 nil)
                (injected-500-2 nil))
            (setq srv
                  (che-host-tcp-listen
                   "127.0.0.1" 0
                   (list
                    :on-data
                    (lambda (conn data)
                      (let* ((proc (plist-get conn :proc))
                             (acc (concat (or (gethash proc conns) "") data))
                             (sep-crlf (string-search "\r\n\r\n" acc))
                             (sep-lf (string-search "\n\n" acc))
                             (sep (cond (sep-crlf (cons sep-crlf 4))
                                        (sep-lf (cons sep-lf 2)))))
                        (puthash proc acc conns)
                        (when sep
                          (let* ((hdr (substring acc 0 (car sep)))
                                 (body (substring acc (+ (car sep) (cdr sep))))
                                 (clen (let ((case-fold-search t))
                                         (if (string-match "Content-Length:[ \t]*\\([0-9]+\\)" hdr)
                                             (string-to-number (match-string 1 hdr))
                                           0))))
                            (when (>= (string-bytes body) clen)
                              (remhash proc conns)
                              (setq http-idx (1+ http-idx))
                              (cond
                               ((and (= req-count 10) (not injected-500-1))
                                (setq injected-500-1 t)
                                (funcall (plist-get conn :send)
                                         "HTTP/1.1 500 Internal Server Error\r\nContent-Length: 5\r\nConnection: close\r\n\r\nretry")
                                (funcall (plist-get conn :close)))
                               ((and (= req-count 25) (not injected-500-2))
                                (setq injected-500-2 t)
                                (funcall (plist-get conn :send)
                                         "HTTP/1.1 500 Internal Server Error\r\nContent-Length: 5\r\nConnection: close\r\n\r\nretry")
                                (funcall (plist-get conn :close)))
                               (t
                                (setq req-count (1+ req-count))
                                (let ((sse
                                       (if (<= req-count 39)
                                           (let* ((fname (format "f%02d.txt" req-count))
                                                  (args-json (che-host-json-encode
                                                              `((path . ,fname)
                                                                (content . ,(format "step %d" req-count))))))
                                             (concat
                                              (format "data: %s\n\n"
                                                      (che-host-json-encode
                                                       `((choices . [((delta . ((tool_calls . [((index . 0)
                                                                                                (id . ,(format "call_%d" req-count))
                                                                                                (function . ((name . "write")
                                                                                                             (arguments . ,args-json))))]))))]))))
                                              (format "data: %s\n\n"
                                                      (che-host-json-encode
                                                       `((choices . [((delta . ,(che-host-empty-object)) (finish_reason . "tool_calls"))])
                                                         (usage . ((prompt_tokens . 50) (completion_tokens . 10))))))
                                              "data: [DONE]\n\n"))
                                         (concat
                                          (format "data: %s\n\n"
                                                  (che-host-json-encode
                                                   '((choices . [((delta . ((content . "refactor_40_done"))))])
                                                     (usage . ((prompt_tokens . 80) (completion_tokens . 5))))))
                                          "data: [DONE]\n\n"))))
                                  (funcall (plist-get conn :send)
                                           (concat "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n"
                                                   "Content-Length: " (number-to-string (string-bytes sse))
                                                   "\r\nConnection: close\r\n\r\n" sse))
                                  (funcall (plist-get conn :close))))))))))))))
          (let ((che-loop-retry-base-sec 0.05))
            (che-loop-run
             (list :kernel (plist-get rt :kernel)
                   :self-registry (plist-get rt :self-registry)
                   :session sess
                   :prompt "refactor 39 files"
                   :provider "openai"
                   :model "gpt-test"
                   :api-key "k"
                   :base-url (format "http://127.0.0.1:%d" (plist-get srv :port))
                   :profile "p1s"
                   :cwd ws
                   :max-steps 45
                   :on-event (lambda (ev)
                               (when (eq (plist-get ev :type) 'stream_retry)
                                 (setq retries-seen (1+ retries-seen))))
                   :on-done (lambda (r) (setq done-res r)))))
          (should (che-p1-test--drain-until (lambda () done-res) 20.0))
          (should (eq (plist-get done-res :status) 'done))
          (should (string= (plist-get done-res :answer) "refactor_40_done"))
          (should (= retries-seen 2))
          (should (file-exists-p (expand-file-name "f01.txt" ws)))
          (should (file-exists-p (expand-file-name "f39.txt" ws)))

          ;; 100K-scale 2-round zero-duplication compaction test
          (let ((csess (che-session-create :profile "p1cmp" :cwd ws :root tmp))
                (ev-file nil))
            (setq ev-file (expand-file-name "events.jsonl" (che-session-dir csess)))
            (dotimes (i 24)
              (che-session-append csess 'user `((text . ,(format "Req %d %s" i (make-string 1800 ?a)))))
              (che-session-append csess 'assistant
                                  `((text . "")
                                    (tool_calls . [((id . ,(format "tc-%d" i)) (name . "edit")
                                                    (arguments . ((path . ,(format "src/m%d.el" i)))))])))
              (che-session-append csess 'tool_result
                                  `((call_id . ,(format "tc-%d" i)) (name . "edit") (ok . t)
                                    (content . ,(make-string 1800 ?b)))))
            (let ((lines-before (length (split-string (che-host-read-file ev-file) "\n" t)))
                  (c1 nil) (c2 nil))
              (che-context-compact-run
               csess (list :context-window 12000 :summarize-fn (lambda (_d cb) (funcall cb nil)))
               (lambda (r) (setq c1 r)))
              (let ((lines-after-1 (length (split-string (che-host-read-file ev-file) "\n" t))))
                (should (plist-get c1 :compacted))
                ;; Zero duplication: ONLY 1 new compaction line written to events.jsonl!
                (should (= lines-after-1 (1+ lines-before)))
                (should (string-match-p "Active working set:" (plist-get c1 :summary)))
                ;; Append more turns and trigger round 2 compaction
                (dotimes (i 12)
                  (che-session-append csess 'user `((text . ,(format "R2 %d %s" i (make-string 1800 ?c)))))
                  (che-session-append csess 'assistant `((text . ,(make-string 1200 ?d)))))
                (let ((lines-before-2 (length (split-string (che-host-read-file ev-file) "\n" t))))
                  (che-context-compact-run
                   csess (list :context-window 12000 :summarize-fn (lambda (_d cb) (funcall cb nil)))
                   (lambda (r) (setq c2 r)))
                  (let ((lines-after-2 (length (split-string (che-host-read-file ev-file) "\n" t))))
                    (should (plist-get c2 :compacted))
                    (should (= lines-after-2 (1+ lines-before-2))))))
              (should (string-match-p "Branch summary"
                                      (che-context-branch-summary (che-session-entries csess))))
              ;; Verify first_kept_id=:null never drops subsequently appended entries
              (let ((nsess (che-session-create :profile "p1null" :cwd ws :root tmp)))
                (che-session-append nsess 'user '((text . "old")))
                (che-session-append nsess 'compaction
                                    '((summary . "sum") (first_kept_id . :null)))
                (che-session-append nsess 'user '((text . "fresh-after-null")))
                (let ((slice (che-context-compact--active-slice (che-session-entries nsess))))
                  (should (= (length slice) 2))
                  (should (string= (che-types-alist-get (che-session-entry-payload (nth 1 slice)) 'text)
                                   "fresh-after-null"))))
              ;; Verify fallback summary preserves unfinished todos and recent tool errors
              (let* ((e-todo (che-session-entry-create
                              :id "td1" :type 'todos
                              :payload '((items . [((status . "pending") (text . "finish-audit"))
                                                   ((status . "done") (text . "ignored"))]))))
                     (e-err (che-session-entry-create
                             :id "er1" :type 'tool_result
                             :payload '((name . "bash") (ok . :false) (content . "boom failed"))))
                     (sum (che-context-compact-fallback-summary (list e-todo e-err))))
                (should (string-match-p "finish-audit" sum))
                (should-not (string-match-p "ignored" sum))
                (should (string-match-p "boom failed" sum))))))
      (when srv (funcall (plist-get srv :close)))
      (when-let* ((d (plist-get rt :dispose))) (funcall d))
      (delete-directory tmp t))))

(provide 'test-p1-protocol-tools-stress)
;;; test-p1-protocol-tools-stress.el ends here
