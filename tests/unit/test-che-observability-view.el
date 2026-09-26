;;; test-che-observability-view.el --- Tests for runtime views -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-observability-view)

(defmacro che-observability-test-with-store (&rest body)
  "Run BODY with isolated Memory, Trace and evaluation stores."
  `(che-test-with-temp-dir
    (let ((che-memory-file (expand-file-name "memory.md" temp-dir))
          (che-memory-directory (expand-file-name "memory/" temp-dir))
          (che-eval-directory (expand-file-name "evals/" temp-dir))
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-session-wire-enabled t))
      ,@body)))

(defun che-observability-test--wire-record
    (session seq stamp kind &optional turn-id payload)
  "Append a bounded test record to SESSION."
  (let ((target (che-session-wire-file session)))
    (make-directory (file-name-directory target) t)
    (write-region
     (concat
      (json-encode
       (delq nil
             (list (cons 'seq seq)
                   (cons 'timestamp_ms stamp)
                   (cons 'session_id session)
                   (cons 'kind kind)
                   (cons 'policy che-session-wire-policy-profile)
                   (and turn-id (cons 'turn_id turn-id))
                   (cons 'payload payload))))
      "\n")
     nil target t 'silent)))

(ert-deftest che-observability-exports-all-three-native-views ()
  "M7 inspection commands are public and backed by dedicated modes."
  (dolist (command '(che-memory-view-open
                     che-trace-view-open
                     che-eval-view-open
                     che-eval-view-export))
    (should (commandp command)))
  (dolist (mode '(che-memory-view-mode
                  che-trace-view-mode
                  che-eval-view-mode))
    (should (fboundp mode))))

(ert-deftest che-memory-view-row-exposes-provenance-and-policy-state ()
  "Memory rows expose the fields needed for review and tuning."
  (che-observability-test-with-store
   (let* ((item (che-memory-add
                 "Keep edits reversible."
                 :id "reviewed-rule"
                 :scope 'project :scope-id temp-dir
                 :confidence 0.85
                 :source-kind 'user :source-id "message:m1"))
          (columns (cadr (che-memory-view--row item))))
     (should (equal "project" (aref columns 1)))
     (should (equal "recall" (aref columns 2)))
     (should (equal "1.00" (aref columns 3)))
     (should (equal "1.00" (aref columns 4)))
     (should (equal "0" (aref columns 5)))
     (should (equal "" (aref columns 6)))
     (should (equal "0.85" (aref columns 7)))
     (should (equal "normal"
                    (substring-no-properties (aref columns 8))))
     (should (equal "user:message:m1"
                    (substring-no-properties (aref columns 10))))
     (should (equal "active"
                    (substring-no-properties (aref columns 9)))))))

(ert-deftest che-observability-view-keys-all-call-something ()
  "Every key a view binds reaches a function that exists.

A keymap entry can name a function that is not defined, and nothing fails until
someone presses the key.  That happened here: a region edit removed the command
while its binding stayed."
  (dolist (mode '(che-memory-view-mode
                  che-notes-view-mode
                  che-knowledge-view-mode))
    (should (fboundp mode))
    (let ((map (symbol-value (intern (format "%s-map" mode))))
          (unbound nil))
      (map-keymap
       (lambda (_event definition)
         (let ((command (and (symbolp definition) definition)))
           (when (and command (not (fboundp command)))
             (push command unbound))))
       map)
      (should-not unbound))))

(ert-deftest che-notes-view-projects-notes-with-their-header-state ()
  "The notes browser lists notes and marks the ones with a broken header."
  (che-test-with-temp-dir
   (let ((che-notes-directory (expand-file-name "notes/" temp-dir)))
     (require 'che-notes)
     (che-notes-create "build" "A good note" "Body.\n"
                        :kind 'lesson :topics '("release"))
     (make-directory (expand-file-name "build" che-notes-directory) t)
     (with-temp-file (expand-file-name "build/broken.md" che-notes-directory)
       (insert "<!-- che-note: {oops} -->\nBody\n"))
     (should (commandp 'che-notes-view-open))
     (should (fboundp 'che-notes-view-mode))
     (let* ((note (che-notes-get "build" "a-good-note"))
            (columns (cadr (che-notes-view--row note))))
       (should (equal "build/a-good-note" (aref columns 0)))
       (should (equal "lesson" (aref columns 2)))
       (should (equal "release" (aref columns 3)))
       (should (equal "valid" (substring-no-properties (aref columns 6)))))
     (let* ((broken (che-notes-get "build" "broken"))
            (columns (cadr (che-notes-view--row broken))))
       (should (equal "invalid"
                      (substring-no-properties (aref columns 6))))))))

(ert-deftest che-trace-view-reconstructs-wire-records-into-turn-rows ()
  "The Trace view remains a projection over the canonical wire history."
  (che-observability-test-with-store
   (che-observability-test--wire-record "view-session" 1 100
                                         "turn-start" 1)
   (che-observability-test--wire-record
    "view-session" 2 140 "model-usage" 1 '((total_tokens . 9)))
   (che-observability-test--wire-record
    "view-session" 3 180 "turn-ended" 1 '((status . "completed")))
   (let (opened)
     (cl-letf (((symbol-function 'pop-to-buffer)
                (lambda (buffer &rest _args) (setq opened buffer))))
       (che-trace-view-open "view-session"))
     (unwind-protect
         (with-current-buffer opened
           (should (derived-mode-p 'che-trace-view-mode))
           (should (= 1 (length tabulated-list-entries)))
           (let ((columns (cadr (car tabulated-list-entries))))
             (should (equal "completed"
                            (substring-no-properties (aref columns 1))))
             (should (equal "80" (aref columns 2)))
             (should (equal "9" (aref columns 4)))))
       (when (buffer-live-p opened) (kill-buffer opened))))))

(ert-deftest che-eval-view-run-all-keeps-live-scenarios-opt-in ()
  "The default UI suite cannot silently execute provider-backed checks."
  (che-observability-test-with-store
   (let ((che-eval--registry (make-hash-table :test 'equal))
         (che-eval-auto-save nil)
         (offline-runs 0)
         (live-runs 0))
     (che-eval-register
      (che-eval-scenario-create-record
       :schema-version 1 :id "offline" :revision 1 :category "ui"
       :description "offline" :fixture-id "offline-fixture" :fixture nil
       :tags '("offline") :live-p nil
       :function (lambda (_fixture)
                   (setq offline-runs (1+ offline-runs))
                   (list (che-eval-check "offline" t t t)))))
     (che-eval-register
      (che-eval-scenario-create-record
       :schema-version 1 :id "live" :revision 1 :category "ui"
       :description "live" :fixture-id "live-fixture" :fixture nil
       :tags '("live") :live-p t
       :function (lambda (_fixture)
                   (setq live-runs (1+ live-runs))
                   (list (che-eval-check "live" t t t)))))
     (with-temp-buffer
       (che-eval-view-mode)
       (che-test-silently (che-eval-view-run-all)))
     (should (= 1 offline-runs))
     (should (= 0 live-runs)))))

(provide 'test-che-observability-view)
;;; test-che-observability-view.el ends here
