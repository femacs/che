;;; test-che-skill.el --- Declarative skill tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-skill)

(defmacro che-skill-test--isolated (&rest body)
  "Run BODY with isolated skill registries."
  `(let ((che-skill--registry (make-hash-table :test 'eq))
         (che-skill--candidates (make-hash-table :test 'eq))
         (che-skill--discovery-root nil)
         (che-skill--discovered-p nil)
         (che-skill-additional-directories nil)
         (che-extension-trusted-project-roots nil))
     ,@body))

(defun che-skill-test--write (path id instructions &optional tools extra)
  "Write one test manifest at PATH for ID and INSTRUCTIONS."
  (make-directory (file-name-directory path) t)
  (with-temp-file path
    (insert
     (json-encode
      `((id . ,id)
        (revision . "r1")
        (description . "test")
        (instructions . ,instructions)
        (tools . ,(or tools []))
        (capabilityRequirements . ((tools . t)))
        ,@extra)))))

(ert-deftest che-skill-requires-explicit-revision ()
  "Programmatic skills cannot bypass the manifest identity contract."
  (che-skill-test--isolated
   (should-error
    (che-skill-register
     (che-skill-create :id 'missing :instructions "missing" :source 'test)))))

(ert-deftest che-skill-discovery-does-not-parse-manifest-bodies ()
  "Discovery indexes names; malformed content fails only on resolution."
  (che-skill-test--isolated
   (che-test-with-temp-dir
    (let* ((che-skill-user-directory temp-dir)
           (path (expand-file-name "lazy.skill.json" temp-dir)))
      (with-temp-file path (insert "not-json"))
      (should (equal (che-skill-list) '(lazy)))
      (should-error (che-skill-resolve 'lazy))))))

(ert-deftest che-skill-trusted-project-overrides-user-manifest ()
  "Trusted project skill metadata has higher precedence than user data."
  (che-skill-test--isolated
   (che-test-with-temp-dir
    (let* ((project (expand-file-name "project/" temp-dir))
           (user (expand-file-name "user/" temp-dir))
           (che-skill-user-directory user)
           (che-extension-trusted-project-roots (list project)))
      (che-skill-test--write
       (expand-file-name "shared.skill.json" user) "shared" "user")
      (che-skill-test--write
       (expand-file-name ".chat/skills/shared.skill.json" project)
       "shared" "project")
      (should (equal (che-skill-instructions
                      (che-skill-resolve 'shared project))
                     "project"))))))

(ert-deftest che-skill-untrusted-project-is-not-visible ()
  "Project-local skills remain inert until the project is trusted."
  (che-skill-test--isolated
   (che-test-with-temp-dir
    (let* ((project (expand-file-name "project/" temp-dir))
           (che-skill-user-directory
            (expand-file-name "missing-user/" temp-dir)))
      (che-skill-test--write
       (expand-file-name ".chat/skills/local.skill.json" project)
       "local" "project")
      (should-not (memq 'local (che-skill-list project)))
      (should-error (che-skill-resolve 'local project))))))

(ert-deftest che-skill-rejects-versioned-manifests-without-evaluating-text ()
  "Versioned manifests fail closed and instruction text is never evaluated."
  (che-skill-test--isolated
   (che-test-with-temp-dir
    (let* ((che-skill-user-directory temp-dir)
           (che-skill-test-side-effect nil))
      (che-skill-test--write
       (expand-file-name "future.skill.json" temp-dir)
       "future" "knowledge" nil '((schemaVersion . 1)))
      (should-error (che-skill-resolve 'future))
      (che-skill-test--write
       (expand-file-name "data.skill.json" temp-dir)
       "data" "(setq che-skill-test-side-effect t)")
      (should (string-prefix-p
               "(setq" (che-skill-instructions
                         (che-skill-resolve 'data))))
      (should-not che-skill-test-side-effect)))))

(provide 'test-che-skill)
;;; test-che-skill.el ends here
