;;; test-che-process-plan.el --- Typed process plan tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-process-plan)

(defun che-process-plan-test--stage (directory id executable argv)
  "Return a valid stage rooted at DIRECTORY with ID, EXECUTABLE and ARGV."
  `((id . ,id)
    (executable . ,executable)
    (argv . ,argv)
    (directory . ,directory)
    (environmentKeys . ("PATH" "LANG"))
    (timeoutMs . 30000)
    (reads . ("."))
    (writes . ())))

(ert-deftest che-process-plan-normalizes-run-and-effects-without-env-values ()
  "A process run yields canonical resources and one stable effect plan."
  (che-test-with-temp-dir
   (let* ((operation
           `((operation . "process_run")
             (executable . "git")
             (argv . ("status" "--short"))
             (directory . ,temp-dir)
             (environmentKeys . ("PATH" "LANG"))
             (timeoutMs . 30000)
             (reads . ("."))
             (writes . ("result.txt"))
             (stdin . ((kind . "file") (path . "input.txt")))
             (stdout . ((kind . "file") (path . "result.txt")
                        (mode . "truncate")))))
          (normalized (che-process-plan-normalize operation))
          (stage (car (alist-get 'stages normalized)))
          (effects (alist-get 'effectPlan normalized)))
     (should (equal (alist-get 'operation normalized) "process_run"))
     (should (equal (alist-get 'environmentKeys stage) '("LANG" "PATH")))
     (should-not (string-match-p "SECRET=" (prin1-to-string normalized)))
     (should (member (expand-file-name "input.txt"
                                       (alist-get 'directory stage))
                     (alist-get 'reads effects)))
     (should (equal (alist-get 'writes effects)
                    (list (expand-file-name "result.txt"
                                            (alist-get 'directory stage)))))
     (should (= (alist-get 'processCount effects) 1))
     (should (= (length (alist-get 'digest normalized)) 64)))))

(ert-deftest che-process-plan-digest-is-independent-of-effect-set-order ()
  "Equivalent effect sets have the same normalized digest."
  (che-test-with-temp-dir
   (let ((base `((operation . "process_run")
                 (executable . "git")
                 (argv . ("status"))
                 (directory . ,temp-dir)
                 (environmentKeys . ("PATH" "LANG"))
                 (timeoutMs . 1000)
                 (reads . ("b" "a"))
                 (writes . ("d" "c")))))
     (let ((other (copy-tree base)))
       (setcdr (assq 'environmentKeys other) '("LANG" "PATH"))
       (setcdr (assq 'reads other) '("a" "b"))
       (setcdr (assq 'writes other) '("c" "d"))
       (should (equal (alist-get 'digest (che-process-plan-normalize base))
                      (alist-get 'digest
                                 (che-process-plan-normalize other))))))))

(ert-deftest che-process-plan-normalizes-linear-pipeline ()
  "A declared adjacent pipeline preserves argv and combines effects."
  (che-test-with-temp-dir
   (let* ((first (che-process-plan-test--stage
                  temp-dir "search" "rg" '("needle" ".")))
          (second (che-process-plan-test--stage
                   temp-dir "limit" "head" '("-n" "5")))
          (operation
           `((operation . "process_pipeline")
             (stages . (,first ,second))
             (pipes . (((fromStage . "search") (fromStream . "stdout")
                        (toStage . "limit") (toStream . "stdin"))))))
          (normalized (che-process-plan-normalize operation)))
     (should (= (length (alist-get 'stages normalized)) 2))
     (should (= (length (alist-get 'pipes normalized)) 1))
     (should (= (alist-get 'processCount (alist-get 'effectPlan normalized)) 2))
     (should (equal (alist-get 'argv (car (alist-get 'stages normalized)))
                    '("needle" "."))))))

(ert-deftest che-process-plan-refuses-shell-launchers ()
  "A model cannot recover shell strings through a launcher executable."
  (che-test-with-temp-dir
   (should-error
    (che-process-plan-normalize
     `((operation . "process_run")
       (executable . "/bin/sh") (argv . ("-c" "printf ok | head"))
       (directory . ,temp-dir) (environmentKeys . ("PATH"))
       (timeoutMs . 1000) (reads . ()) (writes . ())))
    :type 'che-process-plan-invalid)))

(ert-deftest che-process-plan-refuses-portable-shell-launcher-names ()
  "Platform suffixes cannot bypass the direct executable boundary."
  (che-test-with-temp-dir
   (should-error
    (che-process-plan-normalize
     `((operation . "process_run")
       (executable . "cmd.exe") (argv . ("/c" "echo unsafe"))
       (directory . ,temp-dir) (environmentKeys . ("PATH"))
       (timeoutMs . 1000) (reads . ()) (writes . ())))
    :type 'che-process-plan-invalid)))

(ert-deftest che-process-plan-refuses-unknown-and-duplicate-fields ()
  "The grammar is closed and rejects ambiguous duplicate keys."
  (che-test-with-temp-dir
   (let ((operation
          `((operation . "process_run")
            (executable . "git") (argv . ("status"))
            (directory . ,temp-dir) (environmentKeys . ("PATH"))
            (timeoutMs . 1000) (reads . ()) (writes . ()))))
     (should-error
      (che-process-plan-normalize (append operation '((command . "git status"))))
      :type 'che-process-plan-invalid)
     (should-error
      (che-process-plan-normalize (append operation '((grammarVersion . 1))))
      :type 'che-process-plan-invalid)
     (should-error
      (che-process-plan-normalize
       (append operation '((timeoutMs . 2000))))
      :type 'che-process-plan-invalid))))

(ert-deftest che-process-plan-refuses-invalid-environment-names ()
  "Environment declaration contains names only, never assignments."
  (che-test-with-temp-dir
   (should-error
    (che-process-plan-normalize
     `((operation . "process_run")
       (executable . "git") (argv . ("status"))
       (directory . ,temp-dir) (environmentKeys . ("TOKEN=secret"))
       (timeoutMs . 1000) (reads . ()) (writes . ())))
    :type 'che-process-plan-invalid)))

(ert-deftest che-process-plan-refuses-nonlinear-or-conflicting-pipeline ()
  "Pipeline edges cannot skip stages or share a redirected stream."
  (che-test-with-temp-dir
   (let* ((first (che-process-plan-test--stage temp-dir "one" "rg" '("x")))
          (second (che-process-plan-test--stage temp-dir "two" "head" '("-n" "1")))
          (base
           `((operation . "process_pipeline")
             (stages . (,first ,second))
             (pipes . (((fromStage . "two") (fromStream . "stdout")
                        (toStage . "one") (toStream . "stdin")))))))
     (should-error (che-process-plan-normalize base)
                   :type 'che-process-plan-invalid)
     (setcdr (assq 'pipes base)
             '((((fromStage . "one") (fromStream . "stdout")
                 (toStage . "two") (toStream . "stdin")))))
     (nconc first
            '((stdout . ((kind . "file") (path . "out.txt")
                         (mode . "truncate")))))
     (should-error (che-process-plan-normalize base)
                   :type 'che-process-plan-invalid))))

(ert-deftest che-process-plan-schemas-declare-exact-examples-and-alternatives ()
  "Provider schemas expose the exact grammar and correction path."
  (dolist (operation '(process_run process_pipeline))
    (let ((schema (che-process-plan-json-schema operation)))
      (should (equal (alist-get 'type schema) "object"))
      (should (eq (alist-get 'additionalProperties schema) :json-false))
      (should (alist-get 'x-che-negative-example schema))
      (should (alist-get 'x-che-alternative schema))
      (should (alist-get 'examples schema))
      (should-not (alist-get 'grammarVersion (alist-get 'properties schema)))
      (should (equal (alist-get 'const
                                (alist-get 'operation
                                           (alist-get 'properties schema)))
                     (symbol-name operation))))))

(provide 'test-che-process-plan)
;;; test-che-process-plan.el ends here
