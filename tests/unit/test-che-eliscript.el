;;; test-che-eliscript.el --- Protective unit tests for che-eliscript -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-eliscript)
(require 'che-align)
(require 'che-mdp)

(ert-deftest test-che-eliscript-cold-load-and-status-structure ()
  "Verify cold state has no active worker and returns a complete status plist."
  (unwind-protect
      (progn
        (che-eliscript-deaccelerate-core)
        (che-eliscript-worker-stop)
        (che-eliscript-reset-counters)
        (should-not (che-eliscript-worker-live-p))
        (should-not (che-eliscript-accelerated-p))
        (let ((status (che-eliscript-worker-status)))
          (should (eq (plist-get status :worker-live) nil))
          (should (eq (plist-get status :accelerated) nil))
          (should (= (plist-get status :accelerated-count) 0))
          (should (= (plist-get status :offload-count) 0))
          (should (= (plist-get status :fallback-count) 0))
          (should (= (length (plist-get status :tier1-modules)) 18))))
    (che-eliscript-deaccelerate-core)
    (che-eliscript-worker-stop)))

(ert-deftest test-che-eliscript-root-discovery-and-unavailable-error ()
  "Verify root auto-discovery and `che-eliscript-unavailable-error' when absent."
  (should (stringp (che-eliscript-find-root)))
  (should (file-directory-p (che-eliscript-find-root)))
  (let ((che-eliscript-root "/nonexistent-eliscript-checkout-path")
        (che-eliscript--root-directory "/nonexistent-che-root/")
        (process-environment (cons "CHE_ELISCRIPT_ROOT=/nonexistent-env-path"
                                   process-environment)))
    (should-not (che-eliscript--valid-root-p che-eliscript-root))
    (let ((saved-load-path load-path))
      (unwind-protect
          (progn
            (setq load-path (cl-remove-if (lambda (dir) (string-search "eliscript" dir))
                                          load-path))
            (should-not (che-eliscript-find-root))
            (should-not (che-eliscript-available-p))
            (should-error (che-eliscript-load-libraries)
                          :type 'che-eliscript-unavailable-error))
        (setq load-path saved-load-path)))))

(ert-deftest test-che-eliscript-source-files-and-digest-determinism ()
  "Verify all 19 dual-host source files exist and produce a stable SHA-256 digest."
  (let ((files (che-eliscript-source-files))
        (digest-1 (che-eliscript-sources-digest))
        (digest-2 (che-eliscript-sources-digest)))
    (should (= (length files) 19))
    (dolist (file files)
      (should (file-regular-p file)))
    (should (string-match-p "\\`[0-9a-f]\\{64\\}\\'" digest-1))
    (should (equal digest-1 digest-2))))

(ert-deftest test-che-eliscript-call-worker-refuses-when-stopped-and-call-falls-back ()
  "Verify strict worker call signals when stopped while `che-eliscript-call' falls back."
  (unwind-protect
      (progn
        (che-eliscript-worker-stop)
        (che-eliscript-reset-counters)
        (should-error (che-eliscript-call-worker 'che-align-width "中文")
                      :type 'che-eliscript-worker-error)
        (should (= (che-eliscript-call 'che-align-width "中文") 4))
        (should (= (plist-get (che-eliscript-worker-status) :fallback-count) 1))
        (should (= (plist-get (che-eliscript-worker-status) :offload-count) 0)))
    (che-eliscript-worker-stop)))

(ert-deftest test-che-eliscript-accelerate-predicate-and-deaccelerate-restoration ()
  "Verify acceleration predicate gating and exact function cell restoration."
  (let ((orig-fn (symbol-function 'che-align-column-widths)))
    (unwind-protect
        (progn
          (che-eliscript-deaccelerate-core)
          (che-eliscript-worker-stop)
          (che-eliscript-reset-counters)
          (should-error (che-eliscript-accelerate-function 'che-eliscript--nonexistent-symbol)
                        :type 'void-function)
          (che-eliscript-accelerate-function
           'che-align-column-widths
           (lambda (rows) (>= (length rows) 3)))
          (should (che-eliscript-accelerated-p 'che-align-column-widths))
          (should-not (eq (symbol-function 'che-align-column-widths) orig-fn))
          (should (equal (che-align-column-widths '(("中文" "ab"))) '(4 2)))
          (should (= (plist-get (che-eliscript-worker-status) :fallback-count) 1))
          (che-eliscript-deaccelerate-core)
          (should-not (che-eliscript-accelerated-p 'che-align-column-widths))
          (should (eq (symbol-function 'che-align-column-widths) orig-fn)))
      (che-eliscript-deaccelerate-core))))

(ert-deftest test-che-eliscript-native-batch-helpers-encode-verify-and-restore ()
  "Verify publication encode/verify (`encoded' outcome) and restoration roundtrip helpers."
  (let* ((records '(((id . "rec-1") (count . 7) (tags . ["α" "β"]))
                    ((id . "rec-2") (count . 8) (tags . ["γ"]))))
         (encoded-jsonl (che-eliscript-kernel--publication-encode records))
         (ver-ok (che-eliscript-kernel--publication-verify records encoded-jsonl))
         (ver-bad (che-eliscript-kernel--publication-verify records (concat encoded-jsonl "!")))
         (restored (che-eliscript-kernel--restore-roundtrip records)))
    (should (stringp encoded-jsonl))
    (should (string-suffix-p "\n" encoded-jsonl))
    (should (eq (plist-get ver-ok :outcome) 'equal))
    (should (eq (plist-get ver-ok :matches-source) t))
    (should (eq (plist-get ver-bad :outcome) 'conflict))
    (should (eq (plist-get restored :verified) t))
    (should (= (plist-get restored :records) 2))
    (should (equal (plist-get restored :values) records))))

(provide 'test-che-eliscript)
;;; test-che-eliscript.el ends here
