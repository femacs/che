;;; test-m4-scheduler-dsl.el --- M4 calendar, extended cron & sandbox DSL tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'che)
(require 'che-host)
(require 'che-types)
(require 'che-config)
(require 'che-kernel)
(require 'che-self-model)
(require 'che-scheduler)
(require 'che-scheduler-calendar)
(require 'che-scheduler-expr)
(require 'che-base-cli)
(require 'che-assembly-daemon)

(defun che-m4-test--drain-until (pred &optional timeout-sec)
  "Drain async events until PRED returns non-nil or TIMEOUT-SEC elapses."
  (let ((dl (+ (float-time) (or timeout-sec 5.0))))
    (while (and (< (float-time) dl) (not (funcall pred)))
      (che-host-drain-events 0.01))
    (funcall pred)))

(ert-deftest che-m4-extended-cron-expiry-max-runs-and-restart-idempotency ()
  "Verify L/W/# cron, max_runs, expires_at, jitter, and restart dedup."
  (let* ((tmp (make-temp-file "che-m4-cron-" t))
         (prof "sched1")
         (base-ts (che-scheduler-cal-parts-to-ts 2026 11 1 9 0 0)))
    (unwind-protect
        (progn
          ;; Extended Cron: 5L (last Friday of 2026-11 -> Nov 27), 15W (Nov 15 Sun -> Nov 16), 5#3 (Nov 20)
          (let ((p5l (che-scheduler-preview prof '((mode . "cron") (cron . "0 9 * * 5L")) base-ts 1 tmp))
                (p15w (che-scheduler-preview prof '((mode . "cron") (cron . "0 9 15W * *")) base-ts 1 tmp))
                (p53 (che-scheduler-preview prof '((mode . "cron") (cron . "0 9 * * 5#3")) base-ts 1 tmp)))
            (should (equal (che-types-alist-get (car p5l) 'iso) "2026-11-27T09:00:00Z"))
            (should (equal (che-types-alist-get (car p15w) 'iso) "2026-11-16T09:00:00Z"))
            (should (equal (che-types-alist-get (car p53) 'iso) "2026-11-20T09:00:00Z")))
          ;; Persistent bot/jobs.jsonl with max_runs=2 & expires_at + restart idempotency
          (let* ((j (che-scheduler-add
                     prof
                     `((id . "j-cron-cap")
                       (mode . "cron")
                       (cron . "*/10 * * * *")
                       (max_runs . 2)
                       (expires_at . ,(che-scheduler-cal-parts-to-ts 2026 11 1 9 25 0))
                       (prompt . "tick"))
                     tmp))
                 (fired nil)
                 (t0 (che-scheduler-cal-parts-to-ts 2026 11 1 9 0 0))
                 (t1 (che-scheduler-cal-parts-to-ts 2026 11 1 9 10 0))
                 (t2 (che-scheduler-cal-parts-to-ts 2026 11 1 9 20 0)))
            (should (equal (che-types-alist-get j 'id) "j-cron-cap"))
            (che-scheduler-tick prof t0 (lambda (job slot) (push (cons (che-types-alist-get job 'id) slot) fired)) tmp)
            ;; Simulate restart at exact same slot t0: last_fired_slot must block duplicate!
            (che-scheduler-tick prof t0 (lambda (job slot) (push (cons (che-types-alist-get job 'id) slot) fired)) tmp)
            (should (= (length fired) 1))
            ;; 2nd slot hits max_runs=2
            (che-scheduler-tick prof t1 (lambda (job slot) (push (cons (che-types-alist-get job 'id) slot) fired)) tmp)
            (should (= (length fired) 2))
            ;; 3rd slot blocked by max_runs=2
            (che-scheduler-tick prof t2 (lambda (job slot) (push (cons (che-types-alist-get job 'id) slot) fired)) tmp)
            (should (= (length fired) 2)))
          ;; Interval + jitter + coalesce_one
          (let ((fired2 nil))
            (che-scheduler-add
             prof
             '((id . "j-iv")
               (mode . "interval")
               (interval_sec . 30)
               (jitter_sec . 3)
               (overlap_policy . "coalesce_one"))
             tmp)
            (che-scheduler-tick prof 1005 (lambda (_j s) (push s fired2)) tmp)
            (should (= (length fired2) 1))))
      (delete-directory tmp t))))

(ert-deftest che-m4-calendar-roll-formula-condition-sandbox-and-parity ()
  "Custom calendar, 5 roll rules, formula/condition DSL, injection block & interface parity."
  (let* ((tmp (make-temp-file "che-m4-dsl-" t))
         (prof "desk")
         (git-ws (expand-file-name "repo" tmp))
         (cal-dir (che-config-profile-subdir prof "calendars" tmp))
         (rt nil)
         (srv nil))
    (unwind-protect
        (progn
          (make-directory cal-dir t)
          (make-directory git-ws t)
          ;; Configure holiday 2026-12-31 + Saturday makeup workday 2026-12-26
          (che-host-write-file
           (expand-file-name "cn.json" cal-dir)
           (che-host-json-encode
            '((holidays . ["2026-12-31"])
              (makeup_workdays . ["2026-12-26"])
              (weekend_days . [0 6])
              (custom_closed . []))))
          (let ((cal (che-scheduler-cal-load prof "cn" tmp)))
            ;; 5 roll rules on 2026-12-31 (Thursday holiday)
            (should (null (che-scheduler-cal-roll '(2026 12 31) cal 'strict)))
            (should (null (che-scheduler-cal-roll '(2026 12 31) cal 'skip)))
            (should (equal (che-scheduler-cal-roll '(2026 12 31) cal 'following) '(2027 1 1)))
            (should (equal (che-scheduler-cal-roll '(2026 12 31) cal 'preceding) '(2026 12 30)))
            (should (equal (che-scheduler-cal-roll '(2026 12 31) cal 'modified_following) '(2026 12 30)))
            ;; Complex formula with makeup workday & workdays-until-month-end
            (let* ((expr "(and (or (workday?) (makeup-workday?)) (not (holiday?)) (>= (workdays-until-month-end) 2))")
                   (ts-sat-makeup (che-scheduler-cal-parts-to-ts 2026 12 26 10 0 0))
                   (ts-holiday (che-scheduler-cal-parts-to-ts 2026 12 31 10 0 0)))
              (should (che-scheduler-expr-eval-formula expr ts-sat-makeup cal))
              (should-not (che-scheduler-expr-eval-formula expr ts-holiday cal)))
            ;; Set algebra: union & exclude
            (let* ((from-t (che-scheduler-cal-parts-to-ts 2026 12 1 9 0 0))
                   (u-slots (che-scheduler-expr-next-slots
                             `(:mode "union"
                               :specs ((:mode "once" :at "2026-12-05T09:00:00Z")
                                       (:mode "once" :at "2026-12-10T09:00:00Z")))
                             from-t 5 cal))
                   (e-slots (che-scheduler-expr-next-slots
                             `(:mode "exclude"
                               :base (:mode "union"
                                      :specs ((:mode "once" :at "2026-12-05T09:00:00Z")
                                              (:mode "once" :at "2026-12-10T09:00:00Z")))
                               :exclude (:mode "once" :at "2026-12-05T09:00:00Z"))
                             from-t 5 cal)))
              (should (= (length u-slots) 2))
              (should (= (length e-slots) 1))
              (should (equal (che-scheduler-cal-iso8601 (car e-slots)) "2026-12-10T09:00:00Z")))
            ;; Monthly bysetpos=-1 workday skips 2026-12-31 holiday -> 2026-12-30
            (let ((m-slots (che-scheduler-preview
                            prof
                            '((mode . "calendar") (calendar . "cn") (freq . "monthly")
                              (bysetpos . -1) (roll . "modified_following") (at . "09:30:00"))
                            "2026-12-01T00:00:00Z" 1 tmp)))
              (should (equal (che-types-alist-get (car m-slots) 'iso) "2026-12-30T09:30:00Z")))
            ;; Code injection sandbox rejection (no eval)
            (should-error
             (che-scheduler-expr-eval-formula "(shell-command \"id\")"
                                              (che-scheduler-cal-parts-to-ts 2026 12 26 10 0 0) cal)))
          ;; Async runtime condition `git-dirty?'
          (let ((init-done nil)
                (dirty-val 'unset))
            (che-host-spawn
             (list :argv '("sh" "-c" "git init -q && echo hi > dirty.txt") :cwd git-ws)
             #'ignore #'ignore (lambda (_c _s) (setq init-done t)))
            (should (che-m4-test--drain-until (lambda () init-done)))
            (che-scheduler-expr-eval-condition '(:kind "git-dirty?") git-ws
                                               (lambda (d) (setq dirty-val d)))
            (should (che-m4-test--drain-until (lambda () (not (eq dirty-val 'unset)))))
            (should (eq dirty-val t)))
          ;; Parity across Kernel Port, Self-Model, CLI, and Daemon RPC
          (setq rt (che-assembly-daemon-create (list :profile prof :cwd git-ws :root-dir tmp)))
          (let* ((kernel (plist-get rt :kernel))
                 (reg (plist-get rt :self-registry))
                 (op-res (che-self-operate
                          kernel reg
                          '(:name "schedule.add"
                            :params ((id . "j-parity")
                                     (mode . "formula")
                                     (calendar . "cn")
                                     (formula . "(and (or (workday?) (makeup-workday?)) (not (holiday?)))"))
                            :reason "m4-parity")))
                 (port-list (che-kernel-call kernel 'scheduler 'list)))
            (should (plist-get op-res :ok))
            (should (= (length port-list) 1))
            ;; CLI offline schedule preview parity
            (let* ((out (with-output-to-string
                          (should (= (che-base-cli-main
                                      (list "schedule" "preview"
                                            "--profile" prof "--root" tmp
                                            "--calendar" "cn"
                                            "--expr" "(workday?)"
                                            "--from" "2026-12-26T00:00:00Z"
                                            "--count" "2")
                                      rt)
                                     0))))
                   (slots (che-host-json-decode (string-trim out))))
              (should (= (length slots) 2))
              (should (string-prefix-p "2026-12-26" (che-types-alist-get (car slots) 'iso))))
            ;; Daemon RPC parity
            (setq srv (funcall (plist-get rt :start-daemon) (list :port 0 :keepalive-sec 60)))
            (let ((rpc-done nil)
                  (rpc-body ""))
              (che-host-http-stream
               (list :method "POST"
                     :url (concat (plist-get srv :url) "/rpc")
                     :headers `(("Authorization" . ,(concat "Bearer " (plist-get srv :token)))
                                ("Content-Type" . "application/json"))
                     :body (che-host-json-encode
                            '((jsonrpc . "2.0") (id . 9) (method . "schedule.list") (params . ()))))
               nil
               (lambda (c) (setq rpc-body (concat rpc-body c)))
               (lambda () (setq rpc-done t))
               (lambda (_e) (setq rpc-done t)))
              (should (che-m4-test--drain-until (lambda () rpc-done)))
              (let ((dec (che-host-json-decode rpc-body)))
                (should (= (length (che-types-alist-get (che-types-alist-get dec 'result) 'jobs)) 1))))))
      (when srv (ignore-errors (funcall (plist-get srv :stop))))
      (when rt (funcall (plist-get rt :dispose)))
      (delete-directory tmp t))))

(provide 'test-m4-scheduler-dsl)
;;; test-m4-scheduler-dsl.el ends here
