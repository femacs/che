;;; test-oss-unit.el --- Protective unit tests for OSS hardening -*- lexical-binding: t; -*-

;;; Commentary:
;; Compact protective unit tests covering the pure helpers introduced during
;; open-source security, reliability, and compliance hardening:
;;   - CSPRNG hex generation and constant-time string equality
;;   - Same-origin checks, credential header stripping, and NO_PROXY matching
;;   - Policy apply_patch path extraction and expanded secret-path guards
;;   - Built-in provider catalog (Gemini present, removed legacy entries nil)
;;   - CLI argument parsing for global -h/-V, subcommand --help, and doctor
;;   - MCP HTTP body extraction (plain JSON and multi-line SSE)
;;   - web_fetch binary Content-Type classification

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'che)
(require 'che-host)
(require 'che-policy)
(require 'che-llm)
(require 'che-llm-models)
(require 'che-base-cli)
(require 'che-mcp)
(require 'che-tools-web)

(ert-deftest che-oss-unit-random-hex-and-secure-equal ()
  "Random hex outputs valid distinct strings; secure-equal handles all cases."
  (let ((a (che-host-random-hex 16))
        (b (che-host-random-hex 16))
        (c (che-host-random-hex 8)))
    (should (stringp a))
    (should (= (length a) 32))
    (should (= (length c) 16))
    (should (string-match-p "\\`[0-9a-f]+\\'" a))
    (should-not (string= a b)))
  (should (che-host-secure-equal-p "tok-123" "tok-123"))
  (should-not (che-host-secure-equal-p "tok-123" "tok-124"))
  (should-not (che-host-secure-equal-p "tok-12" "tok-123"))
  (should-not (che-host-secure-equal-p nil "tok-123"))
  (should-not (che-host-secure-equal-p "tok-123" 123)))

(ert-deftest che-oss-unit-origin-strip-headers-and-no-proxy ()
  "Same-origin check, auth header stripping, and NO_PROXY matching."
  (should (che-host--same-origin-p "https://api.example.com/v1"
                                   "https://API.EXAMPLE.COM:443/v2"))
  (should-not (che-host--same-origin-p "https://api.example.com/v1"
                                       "http://api.example.com/v1"))
  (should-not (che-host--same-origin-p "http://127.0.0.1:8080/a"
                                       "http://127.0.0.1:8081/a"))
  (let ((stripped (che-host--strip-auth-headers
                   '(("Authorization" . "Bearer x")
                     ("x-api-key" . "k")
                     ("Cookie" . "s=1")
                     ("Proxy-Authorization" . "Basic y")
                     ("Content-Type" . "application/json")
                     ("X-Custom" . "keep")))))
    (should (equal stripped '(("Content-Type" . "application/json")
                              ("X-Custom" . "keep")))))
  (let ((prev (getenv "NO_PROXY")))
    (unwind-protect
        (progn
          (setenv "NO_PROXY" "localhost, .internal.local, example.org")
          (should (che-host--no-proxy-p "localhost"))
          (should (che-host--no-proxy-p "svc.internal.local"))
          (should (che-host--no-proxy-p "internal.local"))
          (should (che-host--no-proxy-p "sub.example.org"))
          (should-not (che-host--no-proxy-p "public.example.com"))
          (setenv "NO_PROXY" "*")
          (should (che-host--no-proxy-p "anything.example.com")))
      (setenv "NO_PROXY" prev))))

(ert-deftest che-oss-unit-policy-patch-paths-and-secrets ()
  "Extract all patch target paths and flag sensitive credential paths."
  (let* ((cwd "/tmp/ws")
         (patch (concat "*** Add File: a/new.el\n"
                        "*** Update File: b/mod.el\n"
                        "*** Move to: b/renamed.el\n"
                        "*** Delete File: c/old.el\n"
                        "--- a/d/u.el\n"
                        "+++ b/d/u.el\n"
                        "@@ -1 +1 @@\n-old\n+new\n"))
         (paths (che-policy--extract-paths "apply_patch" (list (cons 'patch patch)) cwd)))
    (should (= (length paths) 5))
    (should (member (expand-file-name "a/new.el" cwd) paths))
    (should (member (expand-file-name "b/mod.el" cwd) paths))
    (should (member (expand-file-name "b/renamed.el" cwd) paths))
    (should (member (expand-file-name "c/old.el" cwd) paths))
    (should (member (expand-file-name "d/u.el" cwd) paths)))
  (should (che-policy--secret-path-p "/tmp/app/.env"))
  (should (che-policy--secret-path-p "/tmp/app/.env.local"))
  (should (che-policy--secret-path-p "/tmp/.che/profiles/personal/daemon.json"))
  (should (che-policy--secret-path-p "/tmp/keys/id_ed25519"))
  (should (che-policy--secret-path-p "/tmp/keys/id_rsa"))
  (should (che-policy--secret-path-p "/tmp/cfg/credentials.json"))
  (should-not (che-policy--secret-path-p "/tmp/app/src/main.el")))

(ert-deftest che-oss-unit-provider-catalog-and-models ()
  "Standard providers are registered; unknown provider returns nil."
  (dolist (id '("openai" "anthropic" "deepseek" "gemini"))
    (should (che-llm-get-provider id)))
  (let ((gem (che-llm-get-provider "gemini")))
    (should (string-match-p "generativelanguage" (or (plist-get gem :base-url) ""))))
  (should (> (or (che-llm-model-context-window "gemini-2.5-pro") 0) 0))
  (should (> (or (che-llm-model-context-window "gemini-2.5-flash") 0) 0))
  (should-not (che-llm-get-provider "nonexistent-provider-id")))

(ert-deftest che-oss-unit-cli-parse-args ()
  "CLI parser handles global -h/-V, subcommand --help, and doctor."
  (should (string= (plist-get (che-base-cli-parse-args '("-h")) :cmd) "help"))
  (should (string= (plist-get (che-base-cli-parse-args '("--help")) :cmd) "help"))
  (should (string= (plist-get (che-base-cli-parse-args '("run" "--help")) :cmd) "help"))
  (should (string= (plist-get (che-base-cli-parse-args '("-V")) :cmd) "version"))
  (should (string= (plist-get (che-base-cli-parse-args '("--version")) :cmd) "version"))
  (let ((doc (che-base-cli-parse-args '("doctor" "--json"))))
    (should (string= (plist-get doc :cmd) "doctor"))
    (should (alist-get "json" (plist-get doc :flags) nil nil #'string=))))

(ert-deftest che-oss-unit-mcp-body-and-web-binary-types ()
  "MCP parses plain JSON and multi-line SSE; web_fetch rejects binary types."
  (should (string= (che-mcp--parse-http-body "  {\"jsonrpc\":\"2.0\",\"id\":1}  ")
                   "{\"jsonrpc\":\"2.0\",\"id\":1}"))
  (let ((sse (concat "event: message\r\n"
                     "data: {\"jsonrpc\":\"2.0\",\r\n"
                     "data: \"id\":2,\"result\":{}}\r\n\r\n"
                     "data: [DONE]\r\n\r\n")))
    (should (string= (che-mcp--parse-http-body sse)
                     "{\"jsonrpc\":\"2.0\",\n\"id\":2,\"result\":{}}")))
  (should (che-tools-web--binary-content-type-p "application/octet-stream"))
  (should (che-tools-web--binary-content-type-p "image/png; charset=binary"))
  (should (che-tools-web--binary-content-type-p "application/pdf"))
  (should (che-tools-web--binary-content-type-p "video/mp4"))
  (should (che-tools-web--binary-content-type-p "audio/mpeg"))
  (should-not (che-tools-web--binary-content-type-p "text/html; charset=utf-8"))
  (should-not (che-tools-web--binary-content-type-p "application/json")))

(provide 'test-oss-unit)
;;; test-oss-unit.el ends here
