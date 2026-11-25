;;; test-m0-session-tools.el --- Integration tests for session, policy, spill, rules, skills, tools -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-host)
(require 'che-types)
(require 'che-session)
(require 'che-policy)
(require 'che-spill)
(require 'che-rules)
(require 'che-skills)
(require 'che-tools)

(defun che-test--drain-until (pred &optional timeout-sec)
  "Drain async host events until PRED returns non-nil or TIMEOUT-SEC elapses."
  (let ((deadline (+ (float-time) (or timeout-sec 5.0))))
    (while (and (not (funcall pred)) (< (float-time) deadline))
      (che-host-drain-events 0.02))
    (funcall pred)))

(ert-deftest che-m0-session-tree-rewind-fork-branch-and-self-heal ()
  "Append-only session handles truncated-line repair, rewind, branch, and fork."
  (let* ((tmp (make-temp-file "che-sess-" t))
         (ws (expand-file-name "ws" tmp)))
    (unwind-protect
        (progn
          (make-directory ws t)
          (let* ((s1 (che-session-create :profile "p1" :cwd ws :root tmp :title "t1"))
                 (e1 (che-session-append s1 'user '((text . "first"))))
                 (e2 (che-session-append s1 'assistant '((text . "reply1"))))
                 (ev-file (expand-file-name "events.jsonl" (che-session-dir s1))))
            ;; Append corrupted incomplete trailing line
            (che-host-append-line ev-file "{\"id\":\"bad\",\"type\":\"user\"")
            (let ((reopened (che-session-open (che-session-dir s1) tmp)))
              (should (plist-get (che-session-runtime-meta reopened) :healed-warning))
              (should (= (length (che-session-entries reopened)) 3))
              ;; Rewind to e1
              (che-session-rewind reopened (che-session-entry-id e1))
              ;; Branch from e1
              (che-session-branch reopened (che-session-entry-id e1) "branch-prompt")
              (should (= (length (che-session-entries reopened)) 3))
              ;; Fork from e2 creates independent session
              (let ((child (che-session-fork s1 (che-session-entry-id e2) "forked")))
                (should-not (string= (che-session-id child) (che-session-id s1)))
                (should (= (length (che-session-entries child)) 3)))
              (should (>= (length (che-session-list "p1" tmp)) 2))
              (should (che-session-latest "p1" tmp)))))
      (delete-directory tmp t))))

(ert-deftest che-m0-policy-rules-skills-spill-and-all-tools ()
  "Exercises rules, progressive skills, spill >16384 chars, policy, and all 11+ tools."
  (let* ((tmp (make-temp-file "che-tools-" t))
         (ws (expand-file-name "ws" tmp))
         (sub (expand-file-name "sub" ws))
         (reg (che-tools-default-registry)))
    (unwind-protect
        (progn
          (make-directory sub t)
          (che-host-write-file (expand-file-name "AGENTS.md" ws) "Workspace rule A.")
          (che-host-write-file (expand-file-name "AGENTS.md" sub) "Subdir rule B.")
          (che-host-write-file (expand-file-name ".che/skills/demo-skill/SKILL.md" ws)
                               "---\nname: demo-skill\ndescription: Demo desc\n---\nFull body here.")
          (let* ((rules (che-rules-load sub "default" ws tmp))
                 (skills (che-skills-discover sub "default" nil tmp))
                 (sess (che-session-create :profile "default" :cwd ws :root tmp
                                           :approve-mode 'auto-workspace))
                 (ctx-p (list :cwd ws :session sess :session-dir (che-session-dir sess)
                              :skills skills)))
            ;; Rules & Skills verification
            (should (= (length rules) 2))
            (should (string-match-p "Workspace rule A" (che-rules-format rules)))
            (should (string-match-p "Subdir rule B" (che-rules-format rules)))
            (should (= (length skills) 1))
            (should-not (plist-get (che-skill-entry-metadata (car skills)) :loaded-p))
            ;; skill_load loads body on demand
            (let ((sk-res nil))
              (che-tools-dispatch
               reg (che-tool-call-create :id "c-sk" :name "skill_load"
                                          :arguments '((name . "demo-skill")))
               ctx-p (lambda (r) (setq sk-res r)))
              (should (che-test--drain-until (lambda () sk-res)))
              (should (che-tool-result-ok sk-res))
              (should (string-match-p "Full body here" (che-tool-result-content sk-res))))
            ;; write -> read -> edit -> apply_patch
            (let ((wres nil) (rres nil) (eres nil) (pres nil))
              (che-tools-dispatch
               reg (che-tool-call-create :id "c-w" :name "write"
                                          :arguments '((path . "a.txt") (content . "line1\nline2\nline3\n")))
               ctx-p (lambda (r) (setq wres r)))
              (should (che-test--drain-until (lambda () wres)))
              (should (che-tool-result-ok wres))
              (che-tools-dispatch
               reg (che-tool-call-create :id "c-e" :name "edit"
                                          :arguments '((path . "a.txt") (old_string . "line2") (new_string . "TWO")))
               ctx-p (lambda (r) (setq eres r)))
              (should (che-test--drain-until (lambda () eres)))
              (should (che-tool-result-ok eres))
              (che-tools-dispatch
               reg (che-tool-call-create
                    :id "c-p" :name "apply_patch"
                    :arguments `((patch . ,(concat "*** Begin Patch\n"
                                                   "*** Update File: a.txt\n"
                                                   "@@\n"
                                                   " line1\n"
                                                   "-TWO\n"
                                                   "+TWO_PATCHED\n"
                                                   "*** End Patch\n"))))
               ctx-p (lambda (r) (setq pres r)))
              (should (che-test--drain-until (lambda () pres)))
              (should (che-tool-result-ok pres))
              (che-tools-dispatch
               reg (che-tool-call-create :id "c-r" :name "read"
                                          :arguments '((path . "a.txt")))
               ctx-p (lambda (r) (setq rres r)))
              (should (che-test--drain-until (lambda () rres)))
              (should (string-match-p "TWO_PATCHED" (che-tool-result-content rres))))
            ;; Big write + spill (>16384 chars) via bash stdout
            (let ((bres nil) (gres nil) (fres nil))
              (che-tools-dispatch
               reg (che-tool-call-create
                    :id "c-big" :name "bash"
                    :arguments '((command . "python3 -c \"print('X'*20000)\" 2>/dev/null || printf '%020000d\\n' 1")))
               ctx-p (lambda (r) (setq bres r)))
              (should (che-test--drain-until (lambda () bres)))
              (should (che-tool-result-truncated-p bres))
              (should (file-regular-p (che-tool-result-spill-path bres)))
              (che-tools-dispatch
               reg (che-tool-call-create :id "c-g" :name "glob"
                                          :arguments '((pattern . "*.txt")))
               ctx-p (lambda (r) (setq fres r)))
              (should (che-test--drain-until (lambda () fres)))
              (should (string-match-p "a.txt" (che-tool-result-content fres)))
              (che-tools-dispatch
               reg (che-tool-call-create :id "c-gr" :name "grep"
                                          :arguments '((pattern . "TWO_PATCHED")))
               ctx-p (lambda (r) (setq gres r)))
              (should (che-test--drain-until (lambda () gres)))
              (should (string-match-p "TWO_PATCHED" (che-tool-result-content gres))))
            ;; todo + plan_enter/plan_exit + policy checks
            (let ((td nil) (pe nil) (px nil))
              (che-tools-dispatch
               reg (che-tool-call-create
                    :id "c-td" :name "todo"
                    :arguments `((action . "set")
                                 (items . (((status . "in_progress") (content . "verify"))))))
               ctx-p (lambda (r) (setq td r)))
              (should (che-test--drain-until (lambda () td)))
              (should (string-match-p "verify" (che-tool-result-content td)))
              (che-tools-dispatch
               reg (che-tool-call-create :id "c-pe" :name "plan_enter" :arguments nil)
               ctx-p (lambda (r) (setq pe r)))
              (should (che-test--drain-until (lambda () pe)))
              (should (eq (che-session-approve-mode sess) 'readonly))
              (should (eq (plist-get (che-policy-evaluate
                                      (list :tool "write" :mode 'readonly :workspace ws))
                                     :decision)
                          'deny))
              (che-tools-dispatch
               reg (che-tool-call-create :id "c-px" :name "plan_exit" :arguments nil)
               ctx-p (lambda (r) (setq px r)))
              (should (che-test--drain-until (lambda () px)))
              (should (eq (che-session-approve-mode sess) 'auto-workspace)))))
      (delete-directory tmp t))))

(provide 'test-m0-session-tools)
;;; test-m0-session-tools.el ends here
