;;; test-m3-profile-memory-self.el --- M3 multi-profile, FTS5 memory & self-model tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'che)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)
(require 'che-self-model)
(require 'che-config)
(require 'che-memory)
(require 'che-tools)
(require 'che-loop)
(require 'che-assembly-core)

(defun che-m3-test--drain-until (pred &optional timeout-sec)
  "Drain async events until PRED returns non-nil or TIMEOUT-SEC elapses."
  (let ((dl (+ (float-time) (or timeout-sec 5.0))))
    (while (and (< (float-time) dl) (not (funcall pred)))
      (che-host-drain-events 0.01))
    (funcall pred)))

(ert-deftest che-m3-multi-profile-dual-isolation ()
  "Profiles personal/work/team-a isolate physical roots and kernel scopes cleanly."
  (let* ((tmp (make-temp-file "che-m3-prof-" t))
         (parent-k (che-kernel-create-context "shared-root"))
         (rt-p nil) (rt-w nil) (rt-t nil))
    (unwind-protect
        (progn
          (setq rt-p (che-assembly-core-create (list :profile "personal" :cwd tmp :root-dir tmp :parent-kernel parent-k))
                rt-w (che-assembly-core-create (list :profile "work" :cwd tmp :root-dir tmp :parent-kernel parent-k))
                rt-t (che-assembly-core-create (list :profile "team-a" :cwd tmp :root-dir tmp :parent-kernel parent-k)))
          (should (eq (plist-get rt-p :profile-kind) 'personal))
          (should (eq (plist-get rt-w :profile-kind) 'work))
          (should (eq (plist-get rt-t :profile-kind) 'team))
          ;; Root context stays free of child bindings
          (should-not (che-kernel-get-binding parent-k 'memory t))
          (should-not (che-kernel-get-binding parent-k 'session t))
          ;; Distinct profile notes
          (let ((done-cnt 0))
            (che-memory-save "personal" 'notes "alpha-personal-only" (list :root tmp :id "n-p") (lambda (_r) (setq done-cnt (1+ done-cnt))))
            (che-memory-save "work" 'notes "beta-work-budget" (list :root tmp :id "n-w") (lambda (_r) (setq done-cnt (1+ done-cnt))))
            (che-memory-save "team-a" 'notes "gamma-team-sprint" (list :root tmp :id "n-t") (lambda (_r) (setq done-cnt (1+ done-cnt))))
            (should (che-m3-test--drain-until (lambda () (= done-cnt 3)))))
          (let ((hit-p nil) (hit-w nil))
            (che-memory-search "personal" "budget" (list :root tmp) (lambda (r) (setq hit-p r)))
            (che-memory-search "work" "budget" (list :root tmp) (lambda (r) (setq hit-w r)))
            (should (che-m3-test--drain-until (lambda () (and hit-p hit-w))))
            (should (= (length (plist-get hit-p :hits)) 0))
            (should (= (length (plist-get hit-w :hits)) 1)))
          ;; Cross-profile tool boundary enforcement
          (let ((tool-res nil))
            (che-tools-dispatch
             (che-kernel-call (plist-get rt-p :kernel) 'tools 'registry)
             (che-tool-call-create :id "c-x" :name "memory"
                                   :arguments '((op . "list") (profile . "work")))
             (list :profile "personal" :root-dir tmp)
             (lambda (r) (setq tool-res r)))
            (should (che-m3-test--drain-until (lambda () tool-res)))
            (should-not (che-tool-result-ok tool-res))
            (should (string-search "denied" (che-tool-result-content tool-res)))))
      (when rt-t (funcall (plist-get rt-t :dispose)))
      (when rt-w (funcall (plist-get rt-w :dispose)))
      (when rt-p (funcall (plist-get rt-p :dispose)))
      (che-kernel-dispose-context parent-k)
      (delete-directory tmp t))))

(ert-deftest che-m3-memory-layers-secret-guard-fts-rebuild-and-epoch-freeze ()
  "Secret Guard, decay, deleted DB FTS5 rebuild, RO knowledge, and Epoch SHA freeze."
  (let* ((tmp (make-temp-file "che-m3-mem-" t))
         (prof "work")
         (rt nil)
         (mock-llm nil)
         (captured-bodies nil)
         (turn-no 0))
    (unwind-protect
        (progn
          (che-config-ensure-profile prof tmp)
          (che-host-write-file
           (expand-file-name "handbook.md" (che-config-profile-subdir prof "knowledge" tmp))
           "Deployment checklist requires signed tags.")
          ;; 1. RO knowledge & Secret Guard
          (let ((ro-res (che-memory-save prof 'knowledge "mutate" (list :root tmp)))
                (sec-res (che-memory-save prof 'notes
                                          (concat "api key is " "sk-" "secret123456")
                                          (list :root tmp :id "bad-sec"))))
            (should-not (plist-get ro-res :ok))
            (should-not (plist-get sec-res :ok))
            (should-not (file-regular-p
                         (expand-file-name "bad-sec.md"
                                           (che-config-profile-subdir prof "memory/notes" tmp)))))
          ;; 2. Decay pruning
          (let ((done 0)
                (old-ts (- (che-host-now-ms) (* 40 86400000))))
            (che-memory-save prof 'ephemeral "ancient-stale-fact"
                             (list :root tmp :id "eph-old" :created-at-ms old-ts)
                             (lambda (_r) (setq done (1+ done))))
            (che-memory-save prof 'ephemeral "fresh-working-note"
                             (list :root tmp :id "eph-new")
                             (lambda (_r) (setq done (1+ done))))
            (che-memory-save prof 'notes "durable-architecture-fact"
                             (list :root tmp :id "note-1")
                             (lambda (_r) (setq done (1+ done))))
            (should (che-m3-test--drain-until (lambda () (= done 3)))))
          (let ((dec-res nil))
            (che-memory-decay prof tmp nil nil (lambda (r) (setq dec-res r)))
            (should (che-m3-test--drain-until (lambda () dec-res)))
            (should (= (plist-get dec-res :pruned) 1))
            (should (= (plist-get dec-res :kept) 1)))
          ;; 3. Delete FTS DB and verify search rebuilds and finds entries
          (let ((db (che-memory-fts-db-path prof tmp))
                (sres nil))
            (when (file-regular-p db) (delete-file db))
            (che-memory-search prof "signed" (list :root tmp) (lambda (r) (setq sres r)))
            (should (che-m3-test--drain-until (lambda () sres)))
            (should (>= (length (plist-get sres :hits)) 1)))
          ;; 4. Mid-turn memory(save) keeps current turn frozen prefix SHA-256 unchanged
          (setq mock-llm
                (che-host-tcp-listen
                 "127.0.0.1" 0
                 (list :on-data
                       (lambda (conn data)
                         (push data captured-bodies)
                         (setq turn-no (1+ turn-no))
                         (let* ((body
                                 (if (= turn-no 1)
                                     (concat
                                      "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n\r\n"
                                      "data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"tc-mem\",\"type\":\"function\",\"function\":{\"name\":\"memory\",\"arguments\":\"{\\\"op\\\":\\\"save\\\",\\\"layer\\\":\\\"notes\\\",\\\"id\\\":\\\"mid1\\\",\\\"text\\\":\\\"mid-turn-saved-memory\\\"}\"}}]}}]}\n\n"
                                      "data: [DONE]\n\n")
                                   (concat
                                    "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n\r\n"
                                    "data: {\"choices\":[{\"delta\":{\"content\":\"done\"}}]}\n\n"
                                    "data: [DONE]\n\n"))))
                           (funcall (plist-get conn :send) body)
                           (funcall (plist-get conn :close)))))))
          (setq rt (che-assembly-core-create (list :profile prof :cwd tmp :root-dir tmp)))
          (let* ((sess (che-session-create :profile prof :cwd tmp :root tmp :approve-mode 'full-auto))
                 (done-res nil))
            (che-loop-run
             (list :kernel (plist-get rt :kernel)
                   :self-registry (plist-get rt :self-registry)
                   :session sess
                   :profile prof
                   :root-dir tmp
                   :cwd tmp
                   :prompt "save fact then answer"
                   :provider "openai"
                   :model "mock"
                   :api-key "k"
                   :base-url (format "http://127.0.0.1:%d/v1" (plist-get mock-llm :port))
                   :on-done (lambda (r) (setq done-res r))))
            (should (che-m3-test--drain-until (lambda () done-res) 6.0))
            (should (eq (plist-get done-res :status) 'done))
            (let* ((reqs (nreverse captured-bodies))
                   (extract-sys
                    (lambda (raw)
                      (let* ((sep (or (string-search "\r\n\r\n" raw) (string-search "\n\n" raw)))
                             (json-part (substring raw (+ sep (if (string-search "\r\n\r\n" raw) 4 2))))
                             (obj (che-host-json-decode json-part))
                             (msgs (che-types-alist-get obj 'messages)))
                        (che-types-alist-get (car msgs) 'content)))))
              (should (= (length reqs) 2))
              (should (string= (che-host-sha256 (funcall extract-sys (nth 0 reqs)))
                               (che-host-sha256 (funcall extract-sys (nth 1 reqs))))))
            ;; Next epoch snapshot sees mid-turn saved memory
            (should (string-search "mid-turn-saved-memory" (che-memory-snapshot prof tmp)))))
      (when mock-llm (ignore-errors (funcall (plist-get mock-llm :close))))
      (when rt (funcall (plist-get rt :dispose)))
      (delete-directory tmp t))))

(ert-deftest che-m3-self-model-8dim-redaction-pagination-reflect-and-m5-gate ()
  "Full 8-dim explain_capability, trace redaction/pagination, reflect & M5 gate."
  (let* ((tmp (make-temp-file "che-m3-self-" t))
         (rt (che-assembly-core-create (list :profile "selfm3" :cwd tmp :root-dir tmp)))
         (ctx (plist-get rt :kernel))
         (reg (plist-get rt :self-registry)))
    (unwind-protect
        (progn
          ;; Register a degraded `mcp' Fiber + `mcp_ping' tool
          (che-kernel-register
           ctx (list :name 'mcp
                     :provides '(mcp-test)
                     :requires '(nonexistent-dep)))
          (che-kernel-reconcile ctx)
          (che-kernel-call
           ctx 'tools 'register
           (che-tool-create :name "mcp_ping"
                            :owner (gethash 'mcp (che-kernel-context-fibers ctx))
                            :concurrency 'parallel :read-only-p t
                            :risk 'safe :description "Ping MCP." :fn #'ignore))
          (let ((exp (che-self-inspect ctx reg 'explain_capability '(:target "mcp_ping"))))
            (should (equal (alist-get 'capability exp) "mcp_ping"))
            (should (eq (alist-get 'healthy exp) :false))
            (should (equal (alist-get 'status exp) "degraded"))
            (should (alist-get 'dependencies exp))
            (should (alist-get 'evidence exp)))
          ;; Run operations: authorized + unauthorized + secret-bearing target
          (che-self-operate ctx reg (list :name "config.show"
                                          :target (concat "cfg-" "sk-" "secret987654")
                                          :reason "inspect"))
          (che-self-operate ctx reg (list :name "session.set_mode"
                                          :reason "blocked"
                                          :authorize-fn (lambda (_req _s) (list :decision 'deny :reason "no"))))
          ;; M5 gate default off rejects self.evolve.probe
          (let ((r-off (che-self-operate ctx reg (list :name "self.evolve.probe" :reason "test")))
                (r-on (che-self-operate ctx reg (list :name "self.evolve.probe" :reason "test" :allow-self-evolve t))))
            (should-not (plist-get r-off :ok))
            (should (string-search "disabled" (plist-get r-off :error)))
            (should (plist-get r-on :ok)))
          ;; Traces redaction & pagination
          (let* ((all-tr (che-self-inspect ctx reg 'traces '(:limit 10 :offset 0)))
                 (page-tr (che-self-inspect ctx reg 'traces '(:limit 2 :offset 1)))
                 (rows (append (alist-get 'traces all-tr) nil))
                 (p-rows (append (alist-get 'traces page-tr) nil)))
            (should (= (length rows) 4))
            (should (= (length p-rows) 2))
            (should (equal (alist-get 'action (car p-rows))
                           (alist-get 'action (nth 1 rows))))
            (should-not (cl-some (lambda (r) (string-search "secret987654" (or (alist-get 'target r) "")))
                                 rows)))
          ;; Hypothesis-only reflection
          (let* ((refl (che-self-inspect ctx reg 'reflect '(:limit 5)))
                 (cands (append (alist-get 'candidates refl) nil)))
            (should (eq (alist-get 'mutated refl) :false))
            (should (>= (length cands) 1))
            (dolist (c cands)
              (should (equal (alist-get 'kind c) "hypothesis"))
              (should (> (length (alist-get 'citations c)) 0)))))
      (funcall (plist-get rt :dispose))
      (delete-directory tmp t))))

(provide 'test-m3-profile-memory-self)
;;; test-m3-profile-memory-self.el ends here
