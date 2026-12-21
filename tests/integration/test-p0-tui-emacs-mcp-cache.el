;;; test-p0-tui-emacs-mcp-cache.el --- P0 integration acceptance tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Zero-quota offline integration acceptance covering:
;;   - Async TTY hook & interactive TUI (arrows, history, approval, slash cmds)
;;   - Unified M-x che single-buffer chat + editable bottom input page (Emacs)
;;   - Five-region Marker incremental streaming with 0 history rewrites (Emacs)
;;   - Markdown 7 IR/renderer fixes, lossless 'invisible copy, ANSI diff-only
;;   - KV-Cache date-only stability & no synthetic user after tool_result
;;   - True Deferred MCP (>15 tools -> mcp_search + mcp_activate only)
;;   - CLI daemon status/stop & che resume -p against local mock SSE

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'che)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)
(require 'che-session)
(require 'che-context)
(require 'che-markdown)
(require 'che-markdown-ansi)
(require 'che-mcp)
(require 'che-tools)
(require 'che-config)
(require 'che-assembly-core)
(require 'che-base-tui)
(require 'che-base-cli)
(require 'che-base-daemon)

(defun che-p0-test--start-mock-openai-sse (reply-text)
  "Start loopback HTTP server returning SSE reply REPLY-TEXT."
  (let ((conns (make-hash-table :test 'eq)))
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
                (let ((sse (concat
                            (format "data: %s\n\n"
                                    (che-host-json-encode
                                     `((choices . [((delta . ((content . ,reply-text))))]))))
                            (format "data: %s\n\n"
                                    (che-host-json-encode
                                     '((choices . [((delta . ((content . ""))) (finish_reason . "stop"))])
                                       (usage . ((prompt_tokens . 12) (completion_tokens . 5))))))
                            "data: [DONE]\n\n")))
                  (funcall (plist-get conn :send)
                           (concat "HTTP/1.1 200 OK\r\n"
                                   "Content-Type: text/event-stream\r\n"
                                   "Content-Length: " (number-to-string (string-bytes sse)) "\r\n"
                                   "Connection: close\r\n\r\n"
                                   sse))
                  (funcall (plist-get conn :close))))))))))))

(ert-deftest che-p0-tty-open-stdin-utf8-and-tui-keys ()
  "Async TTY stdin hook decodes UTF-8 chunks and TUI handles cursor/history/approval/slash."
  (let* ((tmp (make-temp-file "che-p0-tui-" t))
         (rt (che-assembly-core-create (list :profile "p0t" :cwd tmp :root-dir tmp)))
         (got nil)
         (closed nil))
    (unwind-protect
        (let ((che-host--test-stdin-fn (lambda () t)))
          ;; 1. Virtual async stdin test
          (should (che-host-stdin-tty-p))
          (let* ((h (che-host-tty-open-stdin
                     (lambda (chunk) (push chunk got))
                     (lambda () (setq closed t))))
                 (utf8 (encode-coding-string "你好CH.E" 'utf-8)))
            (funcall (plist-get h :feed) (substring utf8 0 2))
            (funcall (plist-get h :feed) (substring utf8 2))
            (funcall (plist-get h :close))
            (should closed)
            (should (string= (apply #'concat (nreverse got)) "你好CH.E")))
          ;; 2. TUI cursor, word kill, history, multiline, approval & slash commands
          (let ((st (che-base-tui-create-state rt)))
            (setf (che-tui-state-history st) '("second" "first"))
            (che-base-tui-handle-key st "hello world")
            (should (string= (che-tui-state-input st) "hello world"))
            ;; Ctrl-A, Ctrl-E, Left x2, Backspace
            (che-base-tui-handle-key st "\001")
            (should (= (che-tui-state-cursor st) 0))
            (che-base-tui-handle-key st "\005")
            (should (= (che-tui-state-cursor st) 11))
            (che-base-tui-handle-key st "\033[D\033[D\177")
            (should (string= (che-tui-state-input st) "hello wold"))
            ;; Ctrl-W kills previous word (`wo' before cursor in `hello wold'), Ctrl-U kills to BOL, Ctrl-K kills to EOL
            (che-base-tui-handle-key st "\027")
            (should (string= (che-tui-state-input st) "hello ld"))
            (che-base-tui-handle-key st "\025")
            (should (string= (che-tui-state-input st) "ld"))
            (che-base-tui-handle-key st "\013")
            (should (string= (che-tui-state-input st) ""))
            ;; Arrow Up / Down history
            (che-base-tui-handle-key st "\033[A")
            (should (string= (che-tui-state-input st) "second"))
            (che-base-tui-handle-key st "\033[A")
            (should (string= (che-tui-state-input st) "first"))
            (che-base-tui-handle-key st "\033[B")
            (should (string= (che-tui-state-input st) "second"))
            ;; ESC+Enter multiline
            (che-base-tui-handle-key st "\033\rline2")
            (should (string-match-p "\nline2\\'" (che-tui-state-input st)))
            ;; Clear & slash commands
            (che-base-tui-handle-key st "\025")
            (che-base-tui-handle-slash-command st "/model test-model")
            (should (string= (che-session-model (che-tui-state-session st)) "test-model"))
            (che-base-tui-handle-slash-command st "/effort high")
            (should (string= (che-tui-state-reasoning-effort st) "high"))
            (che-base-tui-handle-slash-command st "/branch")
            (should (string-match-p "branch leaf=" (che-tui-state-status-line st)))
            (che-base-tui-handle-slash-command st "/clear")
            (should (null (che-tui-state-messages st)))
            ;; Pending [y/a/n] approval bar
            (let ((ans nil))
              (setf (che-tui-state-pending-approval st)
                    (list :tool "bash" :detail "ls"
                          :reply (lambda (ok _r) (setq ans ok))))
              (let ((frame (mapconcat #'identity (append (che-base-tui-render-lines st) nil) "\n")))
                (should (string-match-p "\\[APPROVE\\?\\]" frame))
                (should (string-match-p "\\[y\\] allow" frame)))
              (che-base-tui-handle-key st "y")
              (should (eq ans t))
              (should (null (che-tui-state-pending-approval st))))))
      (when-let* ((d (plist-get rt :dispose))) (funcall d))
      (delete-directory tmp t))))

(ert-deftest che-p0-markdown-fixes-ansi-diff-and-stable-prefix ()
  "Verify 7 IR/renderer fixes, image/math/paragraph coalesce, ANSI diff-only, and stable prefix."
  ;; 1. Parser features: image, \(...\), \[...\], paragraph coalescing, 4-backtick nested fence
  (let* ((src (concat
               "First line\n"
               "second line with \\(x+1\\) and ![pic](a.png)\n\n"
               "\\[\nE = mc^2\n\\]\n\n"
               "````markdown\n"
               "```elisp\n(+ 1 2)\n```\n"
               "````\n\n"
               "> quoted text\n\n"
               "> [!WARNING]\n> watch out\n\n"
               "- [x] done\n"
               "  1. sub\n\n"
               "---\n\n"
               "| A | B | C |\n| :--- | :---: | ---: |\n| 1 | 2 | 3 |\n"))
         (blocks (che-markdown-parse src)))
    (should (cl-some (lambda (b)
                       (and (eq (plist-get b :kind) 'paragraph)
                            (string-match-p "First line\nsecond line" (plist-get b :raw))
                            (cl-some (lambda (in) (eq (plist-get in :kind) 'image))
                                     (plist-get b :inlines))
                            (cl-some (lambda (in) (eq (plist-get in :kind) 'math))
                                     (plist-get b :inlines))))
                     blocks))
    (should (cl-some (lambda (b)
                       (and (eq (plist-get b :kind) 'math-block)
                            (string-match-p "E = mc\\^2" (plist-get b :raw))))
                     blocks))
    (should (cl-some (lambda (b)
                       (and (eq (plist-get b :kind) 'code)
                            (string= (plist-get b :fence-open) "````markdown")
                            (string= (plist-get b :fence-close) "````")))
                     blocks))
    (should (cl-some (lambda (b) (eq (plist-get b :kind) 'quote)) blocks))
    (should (cl-some (lambda (b)
                       (and (eq (plist-get b :kind) 'callout)
                            (plist-get b :children)))
                     blocks))
    (should (cl-some (lambda (b)
                       (and (eq (plist-get b :kind) 'list-item)
                            (eq (plist-get b :checkbox) 'checked)))
                     blocks))
    (should (cl-some (lambda (b)
                       (and (eq (plist-get b :kind) 'table)
                            (equal (plist-get b :aligns) '(left center right))))
                     blocks)))
  ;; 2. ANSI diff-only +/- tinting
  (let ((che-markdown-ansi-color-p t))
    (should-not (string-match-p "\033\\[32m" (che-markdown-ansi--highlight-line "+x" "python")))
    (should-not (string-match-p "\033\\[31m" (che-markdown-ansi--highlight-line "-x" "elisp")))
    (should (string-match-p "\033\\[32m" (che-markdown-ansi--highlight-line "+added" "diff")))
    (should (string-match-p "\033\\[31m" (che-markdown-ansi--highlight-line "-removed" "patch"))))
  ;; 3. Stable prefix guards unclosed $$, \[, table, quote
  (let ((unclosed-math "# H\n\n$$\nx = 1\n")
        (unclosed-brack "# H\n\n\\[\nx = 1\n")
        (open-table "# H\n\n| A | B |\n| --- | --- |\n| 1 | 2 |")
        (open-quote "# H\n\n> line 1\n> line 2"))
    (should (< (che-markdown-stable-prefix-length unclosed-math) (length unclosed-math)))
    (should (< (che-markdown-stable-prefix-length unclosed-brack) (length unclosed-brack)))
    (should (< (che-markdown-stable-prefix-length open-table) (length open-table)))
    (should (< (che-markdown-stable-prefix-length open-quote) (length open-quote)))))

(ert-deftest che-p0-emacs-unified-workbench-and-incremental-streaming ()
  "M-x che provides unified chat+input page, 0 history rewrites, lossless MD, and inline approval."
  (when (eq (che-host-kind) 'emacs)
    (require 'che-assembly-emacs-client)
    (require 'che-base-emacs)
    (require 'che-markdown-emacs)
    (let* ((tmp (make-temp-file "che-p0-em-" t))
         (rt (che-assembly-emacs-client-create (list :profile "p0e" :cwd tmp :root-dir tmp)))
         (buf nil))
    (unwind-protect
        (progn
          ;; Markdown Emacs lossless rendering check (exact copy without duplicate visible text!)
          (with-temp-buffer
            (che-markdown-insert-emacs
             (concat "Read [spec](https://example.com) and ![img](x.png).\n\n"
                     "> quoted\n\n"
                     "> [!TIP]\n> helpful\n\n"
                     "````md\n```js\n1\n```\n````\n\n"
                     "- [x] done\n"
                     "  1. nested\n\n"
                     "$$\nx=1\n$$\n\n"
                     "---\n\n"
                     "| L | C | R |\n| :--- | :---: | ---: |\n| a | bb | c |\n"))
            (let ((raw (buffer-substring-no-properties (point-min) (point-max))))
              (should (string-match-p "\\[spec\\](https://example\\.com)" raw))
              (should (string-match-p "!\\[img\\](x\\.png)" raw))
              (should-not (string-match-p "\\[image: img\\]" raw))
              (should (string-match-p "> quoted" raw))
              (should-not (string-match-p "┃" raw))
              (should (string-match-p "> \\[!TIP\\]" raw))
              (should (string-match-p "> helpful" raw))
              (should-not (string-match-p "┌─ \\[TIP\\]" raw))
              (should (string-match-p "````md" raw))
              (should (string-match-p "````" raw))
              (should (string-match-p "- \\[x\\] done" raw))
              (should-not (string-match-p "☑" raw))
              (should (string-match-p "  1\\. nested" raw))
              (should (string-match-p "x=1" raw))
              (should (string-match-p "---" raw))
              (should-not (string-match-p "────────" raw))
              (should (string-match-p "┌" raw))
              (should (string-match-p "└" raw))))
          ;; ANSI width adaptation check (max-width=40)
          (let* ((che-markdown-ansi-color-p nil)
                 (rendered (che-markdown-render-ansi "```elisp\n(+ 1 2)\n```\n\n---\n" 40)))
            (dolist (ln (split-string rendered "\n" t))
              (should (<= (string-width ln) 42))))
          ;; True LRU cache order promotion on hit
          (let ((che-markdown-emacs--fontify-cache (make-hash-table :test 'equal))
                (che-markdown-emacs--fontify-order nil))
            (che-markdown-emacs--fontify-code "(+ 1 1)" "elisp")
            (che-markdown-emacs--fontify-code "(+ 2 2)" "elisp")
            (let ((k1 (concat "elisp:" (che-host-sha256 "(+ 1 1)"))))
              (che-markdown-emacs--fontify-code "(+ 1 1)" "elisp")
              (should (string= (car che-markdown-emacs--fontify-order) k1))))
          ;; Unified workbench via M-x che entrypoint with real after-change-functions 0-rewrite proof
          (setq buf (che tmp "p0e"))
          (with-current-buffer buf
            (should-not buffer-read-only)
            (should (get-text-property (point-min) 'read-only))
            ;; Seed 20 committed turns
            (let ((turns nil))
              (dotimes (i 20)
                (push (list :prompt (format "Turn %d" i)
                            :answer (format "Answer %d with **bold**." i))
                      turns))
              (setq che-base-emacs--state
                    (plist-put che-base-emacs--state :turns turns)))
            (che-base-emacs-ui-render-now buf t)
            (let ((hist-beg (marker-position (plist-get che-base-emacs--regions :history-beg)))
                  (hist-end (marker-position (plist-get che-base-emacs--regions :history-end)))
                  (hist-writes 0)
                  (hist-snap nil))
              (setq hist-snap (buffer-substring-no-properties hist-beg hist-end))
              (let ((hook-fn (lambda (beg end _len)
                               (let ((hb (marker-position (plist-get che-base-emacs--regions :history-beg)))
                                     (he (marker-position (plist-get che-base-emacs--regions :history-end))))
                                 (when (and (< beg he) (> end hb))
                                   (setq hist-writes (1+ hist-writes)))))))
                (add-hook 'after-change-functions hook-fn nil t)
                (unwind-protect
                    (progn
                      ;; (a) Cursor inside bottom input draft stays at exact offset while streaming
                      (che-base-emacs-ui-set-input-text "my draft prompt" buf)
                      (goto-char (+ (che-base-emacs-ui-input-start) 8))
                      (dotimes (k 50)
                        (when (= (% k 15) 5)
                          (setq che-base-emacs--state
                                (plist-put che-base-emacs--state :stream-thinking
                                           (concat (plist-get che-base-emacs--state :stream-thinking)
                                                   (format "t%d " k)))))
                        (setq che-base-emacs--state
                              (plist-put che-base-emacs--state :stream-text
                                         (concat (plist-get che-base-emacs--state :stream-text)
                                                 (if (= (% k 10) 9) "\n\n" (format "w%d " k)))))
                        (che-base-emacs-ui-render-now buf))
                      (should (= hist-writes 0))
                      (should (string= (buffer-substring-no-properties
                                        (marker-position (plist-get che-base-emacs--regions :history-beg))
                                        (marker-position (plist-get che-base-emacs--regions :history-end)))
                                       hist-snap))
                      (should (string= (che-base-emacs-ui-input-text buf) "my draft prompt"))
                      (should (= (- (point) (che-base-emacs-ui-input-start)) 8))
                      ;; (b) Cursor moved into history is NOT yanked back down to input box
                      (let ((hist-pt (+ (marker-position (plist-get che-base-emacs--regions :history-beg)) 5)))
                        (goto-char hist-pt)
                        (setq che-base-emacs--state
                              (plist-put che-base-emacs--state :stream-text
                                         (concat (plist-get che-base-emacs--state :stream-text) "extra ")))
                        (che-base-emacs-ui-render-now buf)
                        (should (= (point) hist-pt))
                        (should (= hist-writes 0))))
                  (remove-hook 'after-change-functions hook-fn t))))
            ;; Staged attachment + Work Shelf + slash commands (/files, /branch, /copy)
            (che-emacs--handle-slash "/attach README.md" buf)
            (should (equal (plist-get che-base-emacs--state :staged-attachments) '("README.md")))
            (should (string-match-p "README\\.md" (buffer-substring-no-properties (point-min) (point-max))))
            (should (che-emacs--handle-slash "/files" buf))
            (should (che-emacs--handle-slash "/branch" buf))
            (should (che-emacs--handle-slash "/copy" buf))
            ;; M-p / M-n input history
            (setq che-base-emacs--state
                  (plist-put che-base-emacs--state :input-history '("hist-two" "hist-one")))
            (setq che-base-emacs--state
                  (plist-put che-base-emacs--state :history-idx -1))
            (che-emacs-history-prev)
            (should (string= (che-base-emacs-ui-input-text buf) "hist-two"))
            (che-emacs-history-prev)
            (should (string= (che-base-emacs-ui-input-text buf) "hist-one"))
            (che-emacs-history-next)
            (should (string= (che-base-emacs-ui-input-text buf) "hist-two"))
            (che-emacs-history-next)
            (should (string= (che-base-emacs-ui-input-text buf) ""))
            ;; Real interactive submit -> mock SSE -> tool_call -> inline [Allow]/[Session]/[Deny] -> steer -> done
            (let* ((step 0)
                   (conns (make-hash-table :test 'eq))
                   (mock-srv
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
                                (setq step (1+ step))
                                (let ((sse
                                       (if (= step 1)
                                           (concat
                                            (format "data: %s\n\n"
                                                    (che-host-json-encode
                                                     '((choices . [((delta . ((tool_calls . [((index . 0)
                                                                                               (id . "em_tc1")
                                                                                               (function . ((name . "bash")
                                                                                                            (arguments . "{\"command\":\"echo em_ok\"}"))))]))))]))))
                                            (format "data: %s\n\n"
                                                    (che-host-json-encode
                                                     `((choices . [((delta . ,(che-host-empty-object)) (finish_reason . "tool_calls"))]))))
                                            "data: [DONE]\n\n")
                                         (concat
                                          (format "data: %s\n\n"
                                                  (che-host-json-encode
                                                   '((choices . [((delta . ((content . "wb_interactive_done"))))])
                                                     (usage . ((prompt_tokens . 10) (completion_tokens . 5))))))
                                          "data: [DONE]\n\n"))))
                                  (funcall (plist-get conn :send)
                                           (concat "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n"
                                                   "Content-Length: " (number-to-string (string-bytes sse))
                                                   "\r\nConnection: close\r\n\r\n" sse))
                                  (funcall (plist-get conn :close))))))))))))
              (unwind-protect
                  (progn
                    (setf (che-session-approve-mode (plist-get che-base-emacs--state :session)) 'default)
                    (che-emacs-send
                     "run check" buf
                     (list :provider "openai" :model "gpt-test" :api-key "k"
                           :base-url (format "http://127.0.0.1:%d" (plist-get mock-srv :port))))
                    ;; Submit mid-run steer from bottom editable input area
                    (che-base-emacs-ui-set-input-text "mid-run steer" buf)
                    (che-emacs-submit-input buf)
                    (should (equal (che-run-steer-queue
                                    (plist-get (plist-get che-base-emacs--state :active-run) :run))
                                   '("mid-run steer")))
                    ;; Wait for real inline approval button to appear
                    (let ((dl (+ (float-time) 5.0)))
                      (while (and (null (plist-get che-base-emacs--state :pending-approval))
                                  (< (float-time) dl))
                        (che-host-drain-events 0.02)))
                    (should (plist-get che-base-emacs--state :pending-approval))
                    (let ((txt (buffer-substring-no-properties (point-min) (point-max))))
                      (should (string-match-p "\\[Allow\\]" txt))
                      (should (string-match-p "\\[Session\\]" txt))
                      (should (string-match-p "\\[Deny\\]" txt)))
                    ;; Resolve with 'session -> must NOT escalate whole session to full-auto!
                    (funcall (plist-get (plist-get che-base-emacs--state :pending-approval) :resolve-fn) 'session)
                    (should-not (eq (che-session-approve-mode (plist-get che-base-emacs--state :session)) 'full-auto))
                    (should (member "bash" (plist-get (che-session-runtime-meta (plist-get che-base-emacs--state :session))
                                                      :session-allow-tools)))
                    (let ((dl (+ (float-time) 6.0)))
                      (while (and (plist-get che-base-emacs--state :active-run)
                                  (< (float-time) dl))
                        (che-host-drain-events 0.02)))
                    (should (string-match-p "wb_interactive_done"
                                            (buffer-substring-no-properties (point-min) (point-max)))))
                (funcall (plist-get mock-srv :close))))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (when-let* ((d (plist-get rt :dispose))) (funcall d))
      (delete-directory tmp t)))))

(ert-deftest che-p0-kv-cache-stability-and-no-fake-user ()
  "Runtime tail uses date-only session_date and never appends fake user after tool_result."
  (let* ((tmp (make-temp-file "che-p0-ctx-" t))
         (sess (che-session-create :profile "p0c" :cwd tmp :root tmp)))
    (unwind-protect
        (progn
          (let ((t1 (che-context-format-runtime-tail
                     (list :cwd tmp :profile "p0c" :mode 'default :now "2026-12-21T01:02:03Z")))
                (t2 (che-context-format-runtime-tail
                     (list :cwd tmp :profile "p0c" :mode 'default :now "2026-12-21T23:59:59Z"))))
            (should (string= t1 t2))
            (should (string-match-p "session_date: 2026-12-21" t1))
            (should-not (string-match-p "timestamp:" t1)))
          (che-session-append sess 'user '((text . "check")))
          (che-session-append sess 'assistant
                              '((text . "")
                                (tool_calls . [((id . "tc1") (name . "read") (arguments . ((path . "a"))))])))
          (che-session-append sess 'tool_result
                              '((call_id . "tc1") (name . "read") (ok . t) (content . "ok")))
          (let* ((msgs (che-context-assemble-messages sess (list :cwd tmp :profile "p0c")))
                 (last-role (che-types-alist-get (car (last msgs)) 'role)))
            (should (string= last-role "tool")))
          ;; Multimodal trailing user message must not crash concat
          (che-session-append sess 'user
                              '((parts . [((type . "text") (text . "describe"))
                                          ((type . "image") (mime . "image/png") (data . "AAAA"))])))
          (let* ((msgs2 (che-context-assemble-messages sess (list :cwd tmp :profile "p0c")))
                 (last-c (che-types-alist-get (car (last msgs2)) 'content)))
            (should (listp last-c))
            (should (cl-some (lambda (p) (eq (che-content-part-type p) 'image)) last-c))))
      (delete-directory tmp t))))

(ert-deftest che-p0-true-deferred-mcp-20-tools ()
  "20 MCP tools expose <=2 tools initially (mcp_search + mcp_activate), then activate & call."
  (let* ((reg (che-tools-default-registry))
         (base-count (length (che-tools-names reg)))
         (srv-http nil)
         (connected nil)
         (search-res nil)
         (act-res nil)
         (call-res nil)
         (tool-vec (vconcat
                    (cl-loop for i from 1 to 20
                             collect `((name . ,(format "t_%02d" i))
                                       (description . ,(format "Deferred tool %d" i))
                                       (inputSchema . ((type . "object"))))))))
    (unwind-protect
        (progn
          (let ((bufs (make-hash-table :test 'eq)))
            (setq srv-http
                  (che-host-tcp-listen
                   "127.0.0.1" 0
                   (list
                    :on-data
                    (lambda (conn data)
                      (let* ((proc (plist-get conn :proc))
                             (acc (concat (or (gethash proc bufs) "") data))
                             (sep-crlf (string-search "\r\n\r\n" acc))
                             (sep-lf (string-search "\n\n" acc))
                             (sep (cond (sep-crlf (cons sep-crlf 4))
                                        (sep-lf (cons sep-lf 2)))))
                        (puthash proc acc bufs)
                        (when sep
                          (let* ((hdr (substring acc 0 (car sep)))
                                 (body (substring acc (+ (car sep) (cdr sep))))
                                 (clen (if (string-match "Content-Length:[ \t]*\\([0-9]+\\)" hdr)
                                           (string-to-number (match-string 1 hdr))
                                         0)))
                            (when (>= (string-bytes body) clen)
                              (remhash proc bufs)
                              (let* ((req (che-host-json-decode body))
                                     (id (che-types-alist-get req 'id))
                                     (m (che-types-alist-get req 'method))
                                     (resp (cond
                                            ((string= m "initialize")
                                             `((jsonrpc . "2.0") (id . ,id)
                                               (result . ((protocolVersion . "2024-11-05")))))
                                            ((string= m "tools/list")
                                             `((jsonrpc . "2.0") (id . ,id)
                                               (result . ((tools . ,tool-vec)))))
                                            ((string= m "tools/call")
                                             `((jsonrpc . "2.0") (id . ,id)
                                               (result . ((content . [((type . "text") (text . "deferred_ok"))])))))
                                            (t `((jsonrpc . "2.0") (id . ,id)
                                                 (result . ,(che-host-empty-object))))))
                                     (json (che-host-json-encode resp)))
                                (funcall (plist-get conn :send)
                                         (concat "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n"
                                                 "Content-Length: " (number-to-string (string-bytes json))
                                                 "\r\nConnection: close\r\n\r\n" json))
                                (funcall (plist-get conn :close))))))))))))
          (let ((mcp-srv (che-mcp-connect
                          "srv"
                          (list :transport 'http
                                :url (format "http://127.0.0.1:%d/mcp" (plist-get srv-http :port)))
                          nil (lambda (s) (setq connected s)))))
            (let ((dl (+ (float-time) 5.0)))
              (while (and (not connected) (< (float-time) dl))
                (che-host-drain-events 0.02)))
            (should (= (che-mcp-sync-tools (list mcp-srv) reg) 20))
            (should (<= (- (length (che-tools-names reg)) base-count) 2))
            (should (che-tools-get reg "mcp_search"))
            (should (che-tools-get reg "mcp_activate"))
            (should-not (che-tools-get reg "mcp__srv__t_01"))
            (che-tools-dispatch reg (che-tool-call-create :id "s1" :name "mcp_search"
                                                          :arguments '((query . "t_19")))
                                nil (lambda (r) (setq search-res r)))
            (che-tools-dispatch reg (che-tool-call-create :id "a1" :name "mcp_activate"
                                                          :arguments '((name . "mcp__srv__t_19")))
                                nil (lambda (r) (setq act-res r)))
            (should (che-tool-result-ok search-res))
            (should (string-match-p "mcp__srv__t_19" (che-tool-result-content search-res)))
            (should (che-tool-result-ok act-res))
            (should (che-tools-get reg "mcp__srv__t_19"))
            (che-tools-dispatch reg (che-tool-call-create :id "c1" :name "mcp__srv__t_19"
                                                          :arguments nil)
                                nil (lambda (r) (setq call-res r)))
            (let ((dl2 (+ (float-time) 5.0)))
              (while (and (not call-res) (< (float-time) dl2))
                (che-host-drain-events 0.02)))
            (should (and call-res (che-tool-result-ok call-res)))
            (should (string-match-p "deferred_ok" (che-tool-result-content call-res)))
            (che-mcp-close-server mcp-srv)))
      (when srv-http (funcall (plist-get srv-http :close))))))

(ert-deftest che-p0-cli-daemon-status-and-resume-prompt ()
  "CLI daemon status reports inactive cleanly and `che resume -p` continues a saved session."
  (let* ((tmp (make-temp-file "che-p0-cli-" t))
         (mock (che-p0-test--start-mock-openai-sse "resumed_ok"))
         (sess (che-session-create :profile "p0r" :cwd tmp :root tmp))
         (rt (che-assembly-core-create (list :profile "p0r" :cwd tmp :root-dir tmp))))
    (unwind-protect
        (progn
          (che-session-append sess 'user '((text . "first question")))
          (should (= (che-base-daemon-cli-main (list "status" "--profile" "p0r" "--root" tmp)) 1))
          (let ((out (with-output-to-string
                       (should (= (che-base-cli-main
                                   (list "resume" (che-session-id sess)
                                         "--profile" "p0r"
                                         "--root" tmp
                                         "--cwd" tmp
                                         "--base-url" (format "http://127.0.0.1:%d" (plist-get mock :port))
                                         "--api-key" "test-key"
                                         "--model" "gpt-test"
                                         "-p" "continue")
                                   rt)
                                  0)))))
            (ignore out)
            (let ((reopened (che-session-open (che-session-dir sess) tmp)))
              (should (cl-some (lambda (e)
                                 (and (eq (che-session-entry-type e) 'assistant)
                                      (string-match-p "resumed_ok"
                                                      (or (che-types-alist-get (che-session-entry-payload e) 'text) ""))))
                               (che-session-entries reopened))))))
      (when mock (funcall (plist-get mock :close)))
      (when-let* ((d (plist-get rt :dispose))) (funcall d))
      (delete-directory tmp t))))

(provide 'test-p0-tui-emacs-mcp-cache)
;;; test-p0-tui-emacs-mcp-cache.el ends here
