;;; test-m3-unit.el --- Protective unit tests for M3 profile, memory & self-model -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-config)
(require 'che-memory)
(require 'che-self-model)
(require 'che-kernel)

(ert-deftest che-m3-unit-profile-validation-and-kind ()
  "Profile validator rejects traversal paths and classifies profile kinds."
  (should-error (che-config-validate-profile "../escape"))
  (should-error (che-config-validate-profile "bad/nested"))
  (should (equal (che-config-validate-profile "  work ") "work"))
  (should (eq (che-config-profile-kind "personal") 'personal))
  (should (eq (che-config-profile-kind "work") 'work))
  (should (eq (che-config-profile-kind "team-infra") 'team)))

(ert-deftest che-m3-unit-memory-decay-formula-and-secret-guard ()
  "Exponential decay shrinks strictly with age; Secret Guard detects patterns."
  (let ((s0 (che-memory-decay-score 1.0 0.0 0.15))
        (s10 (che-memory-decay-score 1.0 10.0 0.15))
        (s40 (che-memory-decay-score 1.0 40.0 0.15)))
    (should (> s0 s10))
    (should (> s10 s40))
    (should (< s40 che-memory-default-prune-threshold)))
  (should (che-memory-contains-secret-p (concat "key=" "sk-" "test987654")))
  (should (che-memory-contains-secret-p "Authorization: Bearer abcdef123456"))
  (should (che-memory-contains-secret-p "-----BEGIN RSA PRIVATE KEY-----"))
  (should-not (che-memory-contains-secret-p "normal architectural note")))

(ert-deftest che-m3-unit-self-evolve-default-off-and-hypothesis-tag ()
  "Default self-evolve flag is nil and reflect always outputs hypothesis tags."
  (should-not che-self-allow-evolve)
  (let* ((ctx (che-kernel-create-context "m3u"))
         (reg (che-self-make-registry)))
    (unwind-protect
        (progn
          (che-kernel-register ctx (list :name 'broken :provides '(x) :requires '(missing)))
          (che-kernel-reconcile ctx)
          (let* ((refl (che-self-reflect ctx reg))
                 (cands (append (alist-get 'candidates refl) nil)))
            (should (eq (alist-get 'mutated refl) :false))
            (should (= (length cands) 1))
            (should (equal (alist-get 'kind (car cands)) "hypothesis"))))
      (che-kernel-dispose-context ctx))))

(provide 'test-m3-unit)
;;; test-m3-unit.el ends here
