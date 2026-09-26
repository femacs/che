;;; test-che-work-context.el --- Structured context tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-work-context)

(defmacro che-work-context-test--isolated (&rest body)
  "Run BODY with an empty durable work-context store."
  (declare (indent 0))
  `(che-test-with-temp-dir
    (let ((che-work-context-directory temp-dir)
          (che-work-context--stores (make-hash-table :test 'equal))
          (che-work-context--indexes (make-hash-table :test 'equal)))
      ,@body)))

(ert-deftest che-work-context-rejects-unknown-durable-fields ()
  "Work-context persistence accepts only its sole current structure."
  (che-work-context-test--isolated
    (let* ((session-id "session-invalid")
           (file (che-work-context--file session-id)))
      (with-temp-file file
        (insert
         (json-encode
          `((sessionId . ,session-id) (notes . []) (unexpected . t)))))
      (should-error (che-work-context--load session-id)
                    :type 'che-work-context-invalid)
      (should (file-exists-p file)))))

(defun che-work-context-test--fragment (id authority scope scope-id payload)
  "Return a test fragment."
  (che-context-fragment-create
   :id id :kind 'instruction :authority authority :source-kind 'file
   :source-id id :scope scope :scope-id scope-id :priority 0
   :residency 'compactable :budget-policy 'compact :payload payload
   :status 'active))

(ert-deftest che-work-context-scope-isolates-directory-and-session ()
  "Directory and session scopes cannot leak into siblings or other sessions."
  (che-test-with-temp-dir
   (let* ((root (file-name-as-directory (file-truename temp-dir)))
          (left (expand-file-name "left/a.el" root))
          (right (expand-file-name "right/b.el" root)))
     (make-directory (file-name-directory left) t)
     (make-directory (file-name-directory right) t)
     (let* ((fragments
             (list
              (che-work-context-test--fragment
               "left" 'project 'directory (file-name-directory left) "LEFT")
              (che-work-context-test--fragment
               "session" 'agent 'session "s1" "SESSION")))
            (left-bundle
             (che-context-bundle-build
              fragments :session-id "s1" :project-root root :target-path left))
            (right-bundle
             (che-context-bundle-build
              fragments :session-id "s2" :project-root root :target-path right)))
       (should (equal (mapcar #'che-context-fragment-id
                              (che-context-bundle-fragments left-bundle))
                      '("left" "session")))
       (should-not (che-context-bundle-fragments right-bundle))
       (should (= (length (che-context-bundle-omitted right-bundle)) 2))))))

(ert-deftest che-work-context-authority-and-scope-order-are-deterministic ()
  "Selection orders authority first and specificity second."
  (let* ((fragments
          (list
           (che-work-context-test--fragment "agent" 'agent 'global nil "A")
           (che-work-context-test--fragment "project" 'project 'global nil "P")
           (che-work-context-test--fragment "system" 'system 'global nil "S")))
         (bundle (che-context-bundle-build fragments)))
    (should (equal (mapcar #'che-context-fragment-id
                           (che-context-bundle-fragments bundle))
                   '("system" "project" "agent")))
    (should (equal (che-context-bundle-digest bundle)
                   (che-context-bundle-digest
                    (che-context-bundle-build (reverse fragments)))))))

(ert-deftest che-work-context-deduplicates-one-scope-and-digest ()
  "Repeated attributable content is rendered and budgeted once per scope."
  (che-test-with-temp-dir
   (let* ((canonical (file-name-as-directory (file-truename temp-dir)))
          (spelled (expand-file-name "nested/.." canonical))
          (lower
           (che-work-context-test--fragment
            "duplicate-low" 'project 'directory spelled "SAME"))
          (higher
           (che-work-context-test--fragment
            "duplicate-high" 'project 'directory canonical "SAME")))
     (setf (che-context-fragment-source-id lower) "one-source"
           (che-context-fragment-source-id higher) "one-source"
           (che-context-fragment-priority higher) 20)
     (let* ((bundle
             (che-context-bundle-build
              (list lower higher) :project-root canonical
              :target-path canonical :max-chars 4))
            (duplicate
             (seq-find (lambda (item)
                         (eq (plist-get item :reason) 'duplicate))
                       (che-context-bundle-omitted bundle))))
       (should (equal '("duplicate-high")
                      (mapcar #'che-context-fragment-id
                              (che-context-bundle-fragments bundle))))
       (should (= 4 (che-context-bundle-measured-chars bundle)))
       (should (equal "duplicate-high" (plist-get duplicate :duplicate-of)))
       (should (= 1 (length
                     (che-context-bundle-fragments
                      (che-context-bundle-build
                       (reverse (list lower higher))
                       :project-root canonical :target-path canonical)))))))))

(ert-deftest che-work-context-preserves-identical-bodies-from-distinct-sources ()
  "Equal text from distinct sources remains independently attributable."
  (let* ((left (che-work-context-test--fragment
                "left" 'project 'global nil "SAME"))
         (right (che-work-context-test--fragment
                 "right" 'project 'global nil "SAME"))
         (bundle (che-context-bundle-build (list right left))))
    (should (equal '("left" "right")
                   (mapcar #'che-context-fragment-id
                           (che-context-bundle-fragments bundle))))
    (should-not (seq-find (lambda (item)
                            (eq (plist-get item :reason) 'duplicate))
                          (che-context-bundle-omitted bundle)))))

(ert-deftest che-work-context-budget-explains-omissions ()
  "A bounded bundle keeps an explicit reason for excluded fragments."
  (let* ((first (che-work-context-test--fragment
                 "first" 'system 'global nil "12345"))
         (second (che-work-context-test--fragment
                  "second" 'agent 'global nil "67890"))
         (bundle (che-context-bundle-build (list second first) :max-chars 5)))
    (should (equal (mapcar #'che-context-fragment-id
                           (che-context-bundle-fragments bundle))
                   '("first")))
    (should (equal (plist-get (car (che-context-bundle-omitted bundle)) :reason)
                   'budget))))

(ert-deftest che-work-context-budget-never-trims-protected-fragments ()
  "Resident rules remain selected and expose a protected overflow."
  (let* ((resident (che-work-context-test--fragment
                    "resident" 'project 'global nil "123456"))
         (ordinary (che-work-context-test--fragment
                    "ordinary" 'project 'global nil "x")))
    (setf (che-context-fragment-residency resident) 'protected)
    (let ((bundle (che-context-bundle-build
                   (list ordinary resident) :max-chars 2)))
      (should (equal (mapcar #'che-context-fragment-id
                             (che-context-bundle-fragments bundle))
                     '("resident")))
      (should (seq-some
               (lambda (item)
                 (eq (plist-get item :reason) 'protected-overflow))
               (che-context-bundle-diagnostics bundle))))))

(ert-deftest che-work-note-revision-conflict-preserves-durable-bytes ()
  "A stale writer cannot overwrite the current note."
  (che-work-context-test--isolated
    (let* ((note (che-work-note-upsert
                  "s" "decision.api" '((choice . "v1"))
                  :kind 'decision :source-id "turn:1"))
           (updated (che-work-note-upsert
                     "s" "decision.api" '((choice . "v2"))
                     :expected-revision 1 :kind 'decision :source-id "turn:2"))
           (file (che-work-context--file "s"))
           (before (with-temp-buffer
                     (insert-file-contents-literally file) (buffer-string))))
      (should (= (che-work-note-revision updated) 2))
      (should-error
       (che-work-note-upsert
        "s" "decision.api" '((choice . "stale"))
        :expected-revision 1 :kind 'decision :source-id "turn:1")
       :type 'che-work-context-stale-revision)
      (should (equal before
                     (with-temp-buffer
                       (insert-file-contents-literally file) (buffer-string))))
      (should (equal (che-work-note-value (che-work-note-get "s" (che-work-note-id note)))
                     '((choice . "v2")))))))

(ert-deftest che-work-note-restarts-and-queries-by-kind-tag-and-scope ()
  "Indexed note fields remain queryable after a fresh load."
  (che-work-context-test--isolated
    (che-work-note-upsert
     "s" "next" "run tests" :task-id "task" :kind 'next-step
     :tags '(verification) :scope 'task :scope-id "task" :source-id "turn:3")
    (clrhash che-work-context--stores)
    (let ((notes (che-work-note-list
                  "s" :task-id "task" :kind 'next-step :tag 'verification
                  :status 'active
                  :context '(:session-id "s" :task-id "task"))))
      (should (= (length notes) 1))
      (should (equal (che-work-note-value (car notes)) "run tests")))))

(ert-deftest che-work-note-identity-includes-scope ()
  "The same key in two scopes creates two independently revisioned notes."
  (che-work-context-test--isolated
    (let ((session-note
           (che-work-note-upsert
            "s" "decision.api" "session" :kind 'decision
            :scope 'session :source-id "turn:1"))
          (task-note
           (che-work-note-upsert
            "s" "decision.api" "task" :kind 'decision :task-id "task-1"
            :scope 'task :scope-id "task-1" :source-id "turn:1")))
      (should-not (equal (che-work-note-id session-note)
                         (che-work-note-id task-note)))
      (should (= (length (che-work-note-list "s" :status 'active)) 2))
      (should (= (che-work-note-revision session-note) 1))
      (should (= (che-work-note-revision task-note) 1)))))

(ert-deftest che-work-note-status-and-delete-require-current-revision ()
  "Archival and deletion participate in optimistic concurrency."
  (che-work-context-test--isolated
    (let* ((note (che-work-note-upsert "s" "blocker" "missing tool"
                                        :kind 'blocker :source-id "turn:1"))
           (id (che-work-note-id note))
           (archived (che-work-note-set-status "s" id 1 'archived)))
      (should (= (che-work-note-revision archived) 2))
      (should-error (che-work-note-delete "s" id 1)
                    :type 'che-work-context-stale-revision)
      (should (che-work-note-delete "s" id 2))
      (should-not (che-work-note-get "s" id)))))

(ert-deftest che-work-note-supersede-preserves-both-identities ()
  "Superseding archives the old identity and creates a linked replacement."
  (che-work-context-test--isolated
    (let* ((old (che-work-note-upsert
                 "s" "decision.backend" "one" :kind 'decision
                 :source-id "turn:1"))
           (replacement
            (che-work-note-supersede
             "s" (che-work-note-id old) 1 "decision.backend" "two"
             :source-id "turn:2")))
      (should-not (equal (che-work-note-id old)
                         (che-work-note-id replacement)))
      (should (eq (che-work-note-status
                   (che-work-note-get "s" (che-work-note-id old)))
                  'superseded))
      (should (member (che-work-note-id old)
                      (che-work-note-related-ids replacement)))
      (should (= (length (che-work-note-list "s" :status 'active)) 1)))))

(ert-deftest che-work-note-fragments-never-gain-instruction-authority ()
  "Agent working notes project as Agent evidence, not project rules."
  (che-work-context-test--isolated
    (che-work-note-upsert "s" "guess" "maybe nil" :kind 'hypothesis
                           :source-id "turn:1")
    (let ((fragment
           (car (che-work-note-fragments
                 "s" '(:session-id "s")))))
      (should (eq (che-context-fragment-kind fragment) 'working-note))
      (should (eq (che-context-fragment-authority fragment) 'agent))
      (should (string-match-p "unverified"
                              (che-context-fragment-payload fragment))))))

(provide 'test-che-work-context)
;;; test-che-work-context.el ends here
