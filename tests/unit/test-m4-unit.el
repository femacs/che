;;; test-m4-unit.el --- Protective unit tests for M4 calendar, DSL, HMAC & bot -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-host)
(require 'che-scheduler-calendar)
(require 'che-scheduler-expr)
(require 'che-base-webhook)

(ert-deftest che-m4-unit-rfc4231-hmac-and-webhook-verify ()
  "Host HMAC-SHA256 matches RFC 4231 test vector #1 and webhook verifier."
  (should (equal (che-host-hmac-sha256 (make-string 20 #x0b) "Hi There")
                 "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7"))
  (let* ((sec "s3cr3t")
         (body "{\"ok\":true}")
         (sig (concat "sha256=" (che-host-hmac-sha256 sec body))))
    (should (che-base-webhook-verify-hmac sec body sig))
    (should-not (che-base-webhook-verify-hmac sec body "sha256=0000"))
    (should-not (che-base-webhook-verify-hmac sec body nil))))

(ert-deftest che-m4-unit-calendar-date-math-and-formula-sandbox ()
  "Civil date conversions round-trip and formula evaluator blocks arbitrary symbols."
  (dolist (ymd '((1970 1 1) (2024 2 29) (2026 11 25) (2026 12 31) (2027 1 1)))
    (let ((d (che-scheduler-cal-ymd-to-days (nth 0 ymd) (nth 1 ymd) (nth 2 ymd))))
      (should (equal (che-scheduler-cal-days-to-ymd d) ymd))))
  (let ((cal '(:holidays ("2026-12-31") :makeup_workdays ("2026-12-26") :weekend_days (0 6)))
        (ts (che-scheduler-cal-parts-to-ts 2026 12 28 9 0 0)))
    (should (= (che-scheduler-cal-workdays-until-month-end '(2026 12 28) cal) 2))
    (should-error (che-scheduler-expr-eval-formula "(eval '(+ 1 2))" ts cal))
    (should-error (che-scheduler-expr-eval-formula "(funcall #'ignore)" ts cal))
    (should-error (che-scheduler-expr-eval-condition '(:kind "shell-command")))))

(provide 'test-m4-unit)
;;; test-m4-unit.el ends here
