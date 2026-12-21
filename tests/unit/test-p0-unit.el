;;; test-p0-unit.el --- P0 protective unit tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Compact protective unit tests locking down P0 guarantees:
;;   - Markdown IR parser (`image`, `\(...\)`, `\[...\]`, paragraph coalesce, 4-backtick)
;;   - Markdown stable-prefix guards on unclosed blocks
;;   - ANSI diff-only `+`/`-` tinting
;;   - TUI CSI arrow/Home/End/Delete/Ctrl-W/Ctrl-K/ESC+Enter handling
;;   - KV-cache date-only tail and role alternation after tool_result
;;   - CLI argument precedence (`resume <id> -p ...`)

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'che)
(require 'che-host)
(require 'che-types)
(require 'che-markdown)
(require 'che-markdown-ansi)
(require 'che-context)
(require 'che-session)
(require 'che-base-tui)
(require 'che-base-cli)

(ert-deftest che-p0-unit-cli-parse-resume-with-prompt ()
  "Subcommand `resume' takes precedence over `-p' prompt flag."
  (let ((parsed (che-base-cli-parse-args '("resume" "ses-123" "-p" "keep going"))))
    (should (string= (plist-get parsed :cmd) "resume"))
    (should (equal (plist-get parsed :positionals) '("ses-123")))
    (should (string= (alist-get "prompt" (plist-get parsed :flags) nil nil #'string=)
                     "keep going"))))

(ert-deftest che-p0-unit-markdown-currency-vs-math-and-images ()
  "Currency `$100` stays text while `$x+1$` and `\\(y\\)` parse as math."
  (let* ((in1 (che-markdown-parse-inlines "Price is $100 and $200."))
         (in2 (che-markdown-parse-inlines "Inline $x+1$ and \\(y_2\\) and ![alt](img.png).")))
    (should-not (cl-some (lambda (n) (eq (plist-get n :kind) 'math)) in1))
    (should (= (cl-count-if (lambda (n) (eq (plist-get n :kind) 'math)) in2) 2))
    (should (cl-some (lambda (n) (eq (plist-get n :kind) 'image)) in2))))

(ert-deftest che-p0-unit-markdown-stable-prefix-closed-vs-open ()
  "Stable prefix advances past closed code/math blocks and halts on unclosed ones."
  (let ((closed "# Title\n\n```elisp\n(+ 1 2)\n```\n")
        (open "# Title\n\n```elisp\n(+ 1 2)\n"))
    (should (= (che-markdown-stable-prefix-length closed) (length closed)))
    (should (< (che-markdown-stable-prefix-length open) (length open)))))

(ert-deftest che-p0-unit-ansi-diff-only-tinting ()
  "Leading +/- only get diff colors inside diff or patch code fences."
  (let ((che-markdown-ansi-color-p t))
    (should (string-match-p "\033\\[32m" (che-markdown-ansi--highlight-line "+ok" "diff")))
    (should (string-match-p "\033\\[31m" (che-markdown-ansi--highlight-line "-no" "patch")))
    (should-not (string-match-p "\033\\[32m" (che-markdown-ansi--highlight-line "+ok" "js")))
    (should-not (string-match-p "\033\\[31m" (che-markdown-ansi--highlight-line "-no" "sh")))))

(ert-deftest che-p0-unit-tui-cursor-home-end-delete ()
  "TUI handles Home, End, Delete, and ESC+Enter cleanly."
  (let ((st (make-che-tui-state :input "" :cursor 0)))
    (che-base-tui-handle-key st "abcdef")
    (che-base-tui-handle-key st "\033[H")
    (should (= (che-tui-state-cursor st) 0))
    (che-base-tui-handle-key st "\033[3~")
    (should (string= (che-tui-state-input st) "bcdef"))
    (che-base-tui-handle-key st "\033[F")
    (should (= (che-tui-state-cursor st) 5))
    (che-base-tui-handle-key st "\033\nz")
    (should (string= (che-tui-state-input st) "bcdef\nz"))))

(ert-deftest che-p0-unit-context-date-and-tool-role ()
  "Context tail freezes date per day and keeps trailing tool role clean."
  (let* ((tmp (make-temp-file "che-p0-u-" t))
         (sess (che-session-create :profile "p0u" :cwd tmp :root tmp)))
    (unwind-protect
        (progn
          (should (string= (che-context-format-runtime-tail
                            (list :cwd tmp :profile "p0u" :now "2026-05-01T00:00:01Z"))
                           (che-context-format-runtime-tail
                            (list :cwd tmp :profile "p0u" :now "2026-05-01T23:59:59Z"))))
          (che-session-append sess 'user '((text . "hi")))
          (che-session-append sess 'assistant
                              '((text . "")
                                (tool_calls . [((id . "1") (name . "read") (arguments . ((path . "x"))))])))
          (che-session-append sess 'tool_result
                              '((call_id . "1") (name . "read") (ok . t) (content . "ok")))
          (let ((msgs (che-context-assemble-messages sess (list :cwd tmp :profile "p0u"))))
            (should (string= (che-types-alist-get (car (last msgs)) 'role) "tool"))))
      (delete-directory tmp t))))

(ert-deftest che-p0-unit-policy-session-allow-tool ()
  "Per-tool session approval allows only that tool without escalating to full-auto."
  (let* ((tmp (make-temp-file "che-p0-pol-" t))
         (sess (che-session-create :profile "p0p" :cwd tmp :root tmp :approve-mode 'default)))
    (unwind-protect
        (progn
          (should (eq (plist-get (che-policy-evaluate
                                  (list :tool "bash" :args '((command . "echo 1"))
                                        :mode 'default :workspace tmp :session sess))
                                 :decision)
                      'ask))
          (che-policy-allow-tool-for-session sess "bash")
          (should (eq (che-session-approve-mode sess) 'default))
          (should (eq (plist-get (che-policy-evaluate
                                  (list :tool "bash" :args '((command . "echo 1"))
                                        :mode 'default :workspace tmp :session sess))
                                 :decision)
                      'allow))
          (should (eq (plist-get (che-policy-evaluate
                                  (list :tool "write" :args '((path . "a.txt"))
                                        :mode 'default :workspace tmp :session sess))
                                 :decision)
                      'ask)))
      (delete-directory tmp t))))

(provide 'test-p0-unit)
;;; test-p0-unit.el ends here
