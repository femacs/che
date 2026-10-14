;;; test-che-project.el --- Tests for che-project -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-project)

(defmacro che-project-test--with-owned-tree (&rest body)
  "Run BODY in a relocated owned worktree with a separate source ancestry."
  `(che-test-with-temp-dir
    (require 'che-workspace)
    (let* ((parent (expand-file-name "origin/" temp-dir))
           (source (expand-file-name "repo/" parent))
           (work (expand-file-name "isolated/work/" temp-dir))
           (owner "instruction-owner")
           (che-project-global-agents-file nil)
           (che-project-shared-agents-files nil)
           (che-project--graph-cache (make-hash-table :test 'equal))
           (che-workspace--registry (make-hash-table :test 'equal))
           (record (che-workspace-create-record
                    :id "instruction-workspace" :session-id owner
                    :source-root source :path work :status 'owned-active)))
      (dolist (directory (list source work))
        (make-directory (expand-file-name ".git" directory) t))
      (puthash owner record che-workspace--registry)
      (with-temp-file (expand-file-name "AGENTS.md" parent)
        (insert "ORIGIN-ANCESTOR-RULE"))
      ,@body)))

(ert-deftest che-project-owned-ancestry-survives-relocation-and-scope-selection ()
  "Physical rule provenance survives selection in the logical worktree scope."
  (che-project-test--with-owned-tree
   (let* ((fragments (che-project-context-fragments (list work) owner))
          (inherited (seq-find (lambda (f) (string-match-p "ORIGIN-ANCESTOR-RULE"
                                          (che-context-fragment-payload f))) fragments))
          (bundle (che-context-bundle-build fragments :project-root work :target-path work)))
     (should inherited)
     (should (equal (che-context-fragment-source-path inherited)
                    (file-truename (expand-file-name "AGENTS.md" parent))))
     (should (equal (che-context-fragment-scope-id inherited) (file-truename work)))
     (should (string-match-p "ORIGIN-ANCESTOR-RULE" (che-context-bundle-render bundle)))
     (should-not (che-context-scope-matches-p
                  'directory (che-context-fragment-scope-id inherited)
                  (list :target-path source))))))

(ert-deftest che-project-owned-rules-use-filename-priority-and-worktree-version ()
  "One logical directory chooses one rule, preferring its current worktree copy."
  (che-project-test--with-owned-tree
   (with-temp-file (expand-file-name "AGENTS.md" source) (insert "SOURCE-AGENTS"))
   (with-temp-file (expand-file-name "CLAUDE.md" work) (insert "WORK-CLAUDE"))
   (let ((text (che-context-bundle-render
                (che-context-bundle-build (che-project-context-fragments (list work) owner)
                                          :project-root work :target-path work))))
     (should (string-match-p "SOURCE-AGENTS" text))
     (should-not (string-match-p "WORK-CLAUDE" text)))
   (with-temp-file (expand-file-name "AGENTS.md" work) (insert "CURRENT-WORK-AGENTS"))
   (let ((text (che-context-bundle-render
                (che-context-bundle-build (che-project-context-fragments (list work) owner)
                                          :project-root work :target-path work))))
     (should (string-match-p "CURRENT-WORK-AGENTS" text))
     (should-not (string-match-p "SOURCE-AGENTS" text))
     (should-not (string-match-p "WORK-CLAUDE" text)))))

(ert-deftest che-project-owned-nested-rules-never-leak-to-sibling ()
  "An original nested rule remains confined to its corresponding worktree subtree."
  (che-project-test--with-owned-tree
   (dolist (directory (list (expand-file-name "nested" source)
                           (expand-file-name "nested" work))) (make-directory directory))
   (with-temp-file (expand-file-name "nested/AGENTS.md" source) (insert "NESTED-RULE"))
   (let ((fragments (che-project-context-fragments (list (expand-file-name "nested" work)) owner)))
     (should (string-match-p "NESTED-RULE"
              (che-context-bundle-render (che-context-bundle-build fragments
               :project-root work :target-path (expand-file-name "nested/file.el" work)))))
     (should-not (string-match-p "NESTED-RULE"
                  (che-context-bundle-render (che-context-bundle-build fragments
                   :project-root work :target-path (expand-file-name "sibling/file.el" work))))))))

(ert-deftest che-project-owned-mapping-rejects-foreign-released-and-unrelated-records ()
  "Session identity/status control provenance; the worktree is no physical sandbox."
  (che-project-test--with-owned-tree
   (dolist (status '(released releasing needs-attention))
     (setf (che-workspace-status record) status)
     (should-not (seq-some (lambda (f) (string-match-p "ORIGIN-ANCESTOR-RULE"
                                        (che-context-fragment-payload f)))
                           (che-project-context-fragments (list work) owner))))
   (setf (che-workspace-status record) 'dirty (che-workspace-session-id record) "other")
   (should-not (che-project--owned-rule-workspace work owner))
   (setf (che-workspace-session-id record) owner)
   (should (che-project--owned-rule-workspace work owner))
   (should-not (che-project--owned-rule-workspace parent owner))
   (should (seq-some (lambda (f) (string-match-p "ORIGIN-ANCESTOR-RULE"
                                  (che-context-fragment-payload f)))
                     (che-project-context-fragments (list source) owner)))))

(ert-deftest che-project-owned-dependencies-read-ancestor-and-current-worktree-copies ()
  "Explicit rule reads outside the worktree retain scope and invalidate on counterpart creation."
  (che-project-test--with-owned-tree
   (with-temp-file (expand-file-name "shared.md" parent) (insert "ANCESTOR-DEPENDENCY"))
   (with-temp-file (expand-file-name "rules.md" source) (insert "SOURCE-DEPENDENCY"))
   (with-temp-file (expand-file-name "AGENTS.md" parent)
     (insert "<!-- che-agents: {\"include\":[\"shared.md\",\"/rules.md\"]} -->\nANCESTOR"))
   (let* ((mapping (che-project--owned-rule-workspace work owner))
          (first (che-project-instruction-graph work mapping)))
     (should (eq first (che-project-instruction-graph work mapping)))
     (should-not (plist-get first :diagnostics))
     (let ((text (che-project--render-fragments (plist-get first :fragments))))
       (should (string-match-p "ANCESTOR-DEPENDENCY" text))
       (should (string-match-p "SOURCE-DEPENDENCY" text)))
     (with-temp-file (expand-file-name "rules.md" work) (insert "CURRENT-DEPENDENCY"))
     (let* ((next (che-project-instruction-graph work mapping))
            (text (che-project--render-fragments (plist-get next :fragments))))
       (should-not (eq first next))
       (should (string-match-p "CURRENT-DEPENDENCY" text))
       (should-not (string-match-p "SOURCE-DEPENDENCY" text))))))

(ert-deftest che-project-owned-includes-refuse-symlink-escape-without-restricting-rule-discovery ()
  "The explicit read root is independent from effects but still excludes symlink escapes."
  (che-project-test--with-owned-tree
   (let ((outside (expand-file-name "outside.md" temp-dir)))
     (with-temp-file outside (insert "ESCAPED-RULE"))
     (make-symbolic-link outside (expand-file-name "link.md" parent))
     (with-temp-file (expand-file-name "AGENTS.md" parent)
       (insert "<!-- che-agents: {\"include\":[\"link.md\"]} -->\nANCESTOR"))
     (let ((graph (che-project-instruction-graph work (che-project--owned-rule-workspace work owner))))
       (should (seq-some (lambda (d) (eq (plist-get d :type) 'include-refused))
                         (plist-get graph :diagnostics)))
       (should-not (string-match-p "ESCAPED-RULE"
                    (che-project--render-fragments (plist-get graph :fragments))))))))

(ert-deftest che-project-owned-source-change-and-dirty-status-preserve-correct-cache ()
  "Changing ownership provenance never serves the previous source's ancestry."
  (che-project-test--with-owned-tree
   (let* ((first (che-project-context-fragments (list source work) owner))
          (selected (seq-filter (lambda (f) (string-match-p "ORIGIN-ANCESTOR-RULE"
                                            (che-context-fragment-payload f))) first)))
     (should (= 1 (length selected)))
     (setf (che-workspace-status record) 'dirty)
     (should (equal first (che-project-context-fragments (list source work) owner)))
     (let* ((other-parent (expand-file-name "other/" temp-dir))
            (other-source (expand-file-name "repo/" other-parent)))
       (make-directory other-source t)
       (with-temp-file (expand-file-name "AGENTS.md" other-parent) (insert "OTHER-ANCESTRY"))
       (setf (che-workspace-source-root record) other-source)
       (let ((text (che-project--render-fragments (che-project-context-fragments (list work) owner))))
         (should (string-match-p "OTHER-ANCESTRY" text))
         (should-not (string-match-p "ORIGIN-ANCESTOR-RULE" text)))))))

(ert-deftest che-project-owned-nested-worktree-shadows-the-source-checkout ()
  "A worktree inside its source checkout inherits ancestors once and shadows local rules."
  (che-project-test--with-owned-tree
   (setq work (expand-file-name ".worktrees/unit/" source))
   (make-directory (expand-file-name ".git" work) t)
   (setf (che-workspace-path record) work)
   (with-temp-file (expand-file-name "AGENTS.md" source) (insert "OLD-SOURCE-COPY"))
   (with-temp-file (expand-file-name "AGENTS.md" work) (insert "NESTED-WORKTREE-COPY"))
   (let* ((fragments (che-project-context-fragments (list source work) owner))
          (text (che-context-bundle-render (che-context-bundle-build fragments
                                           :project-root work :target-path work))))
     (should (= 1 (length (seq-filter (lambda (f) (string-match-p "ORIGIN-ANCESTOR-RULE"
                                                   (che-context-fragment-payload f))) fragments))))
     (should (string-match-p "NESTED-WORKTREE-COPY" text))
     (should-not (string-match-p "OLD-SOURCE-COPY" text)))))

(ert-deftest che-project-owned-ancestor-dependency-keeps-parent-precedence ()
  "An inherited include cannot gain local-rule precedence from graph traversal order."
  (che-project-test--with-owned-tree
   (with-temp-file (expand-file-name "shared.md" parent) (insert "INHERITED-INCLUDE"))
   (with-temp-file (expand-file-name "AGENTS.md" parent)
     (insert "<!-- che-agents: {\"include\":[\"shared.md\"]} -->\nANCESTOR"))
   (with-temp-file (expand-file-name "AGENTS.md" work) (insert "LOCAL-OVERRIDE"))
   (let* ((fragments (che-project-context-fragments (list source work) owner))
          (dependency (seq-find (lambda (f) (string-match-p "INHERITED-INCLUDE"
                                           (che-context-fragment-payload f))) fragments))
          (local (seq-find (lambda (f) (string-match-p "LOCAL-OVERRIDE"
                                      (che-context-fragment-payload f))) fragments)))
     (should (< (che-context-fragment-priority dependency)
                (che-context-fragment-priority local))))))

(defmacro che-project-test--with-tree (&rest body)
  "Create a nested project tree and run BODY with root/a/b bound."
  `(che-test-with-temp-dir
    (let* ((root (file-truename temp-dir))
           (a (expand-file-name "a" root))
           (b (expand-file-name "a/b" root)))
      (make-directory b t)
      ,@body)))

(ert-deftest che-project-collects-ancestors-root-first ()
  "Test AGENTS.md files are collected from the root down, root first."
  (che-project-test--with-tree
   (with-temp-file (expand-file-name "AGENTS.md" root)
     (insert "root rules"))
   (with-temp-file (expand-file-name "AGENTS.md" a)
     (insert "a rules"))
   (let* ((all (che-project-collect-agents-files b))
          (local (seq-filter (lambda (f) (string-prefix-p root f)) all)))
     (should (= (length local) 2))
     (should (string-suffix-p "a/AGENTS.md" (nth 1 local))))))

(ert-deftest che-project-shared-rules-reach-native-context-with-user-authority ()
  "Shared CLI instructions survive scope selection outside the project tree."
  (che-project-test--with-tree
   (let* ((shared (expand-file-name "shared.md" root))
          (workspace (expand-file-name "workspace" root))
          (che-project-shared-agents-files (list shared shared))
          (che-project-global-agents-file (expand-file-name "absent.md" root)))
     (make-directory workspace)
     (with-temp-file shared (insert "Installed CLI tools are available."))
     (with-temp-file (expand-file-name "AGENTS.md" workspace)
       (insert "Use the installed hosting CLI for review replies."))
     (let* ((graph (che-project-instruction-graph workspace))
            (fragments (plist-get graph :fragments))
            (global (seq-find (lambda (f) (eq (che-context-fragment-authority f) 'user))
                              fragments)))
       (should (= (length (plist-get graph :source-files)) 2))
       (should (equal (directory-file-name (plist-get graph :project-root)) workspace))
       (should (eq (che-context-fragment-scope global) 'global))
       (require 'che-agent)
       (let ((message (che-agent--context-message global)))
         (should (string-match-p "Installed CLI tools" (che-message-content message)))
         (should (equal (plist-get (che-message-metadata message) :context-source-id)
                        shared)))))))

(ert-deftest che-project-shared-rule-set-change-invalidates-cached-graph ()
  "Selecting a new shared source cannot return the preceding cached policy."
  (che-project-test--with-tree
   (let* ((one (expand-file-name "one.md" root))
          (two (expand-file-name "two.md" root))
          (che-project-global-agents-file nil)
          (che-project-shared-agents-files (list one)))
     (with-temp-file one (insert "SOURCE-ONE"))
     (with-temp-file two (insert "SOURCE-TWO"))
     (should (string-match-p "SOURCE-ONE" (che-project-instructions b)))
     (setq che-project-shared-agents-files (list two))
     (let ((text (che-project-instructions b)))
       (should (string-match-p "SOURCE-TWO" text))
       (should-not (string-match-p "SOURCE-ONE" text))))))

(ert-deftest che-project-instructions-merge-with-source-annotations ()
  "Test merged instructions carry per file source annotations."
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "no-such-global.md" temp-dir)))
     (with-temp-file (expand-file-name "AGENTS.md" root)
       (insert "root rules"))
     (with-temp-file (expand-file-name "AGENTS.md" a)
       (insert "a rules"))
     (let ((text (che-project-instructions b)))
       (should (string-match-p "Project instructions from" text))
       (should (string-match-p "root rules" text))
       (should (string-match-p "a rules" text))
       ;; root content comes before the deeper file content
       (should (< (string-match "root rules" text)
                  (string-match "a rules" text)))))))

(ert-deftest che-project-discovers-claude-source-without-duplicating-agents ()
  (che-project-test--with-tree
   (let ((che-project-global-agents-file (expand-file-name "missing.md" temp-dir)))
     (with-temp-file (expand-file-name "CLAUDE.md" root) (insert "root contract"))
     (with-temp-file (expand-file-name "AGENTS.md" a) (insert "nested contract"))
     (with-temp-file (expand-file-name "CLAUDE.md" a) (insert "unselected contract"))
     (let* ((files (seq-filter (lambda (f) (string-prefix-p root f))
                               (che-project-collect-agents-files b)))
            (text (che-project-instructions b)))
       (should (equal files (list (expand-file-name "CLAUDE.md" root)
                                 (expand-file-name "AGENTS.md" a))))
       (should (string-match-p "root contract" text))
       (should (string-match-p "nested contract" text))
       (should-not (string-match-p "unselected contract" text))))))

(ert-deftest che-project-instructions-includes-global-file-first ()
  "Test the global instructions file precedes local ones."
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "global.md" temp-dir)))
     (with-temp-file che-project-global-agents-file
       (insert "global rules"))
     (with-temp-file (expand-file-name "AGENTS.md" root)
       (insert "root rules"))
     (let ((text (che-project-instructions b)))
       (should (< (string-match "global rules" text)
                  (string-match "root rules" text)))))))

(ert-deftest che-project-instructions-capped-with-marker ()
  "Test oversized merged instructions are truncated with a marker."
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "no-such-global.md" temp-dir))
         (che-project-instructions-max-chars 100))
     (with-temp-file (expand-file-name "AGENTS.md" root)
       (insert (make-string 500 ?r)))
     (let ((text (che-project-instructions b)))
       (should (string-match-p "project instructions truncated" text))))))

(ert-deftest che-project-instructions-partition-declared-residency ()
  "Test a marked span is separated from the rest of the instructions."
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "no-such-global.md" temp-dir)))
     (with-temp-file (expand-file-name "AGENTS.md" root)
       (insert "## Resident Rules <!-- chat:resident -->\n"
               "- RULE-01 never thin out rules\n"
               "## Notes\n"
               "background chatter\n"))
     (let ((parts (che-project-instructions-partitioned b)))
       (should (string-match-p "RULE-01" (plist-get parts :resident)))
       (should-not (string-match-p "chatter" (plist-get parts :resident)))
       (should (string-match-p "chatter" (plist-get parts :compactable)))))))

(ert-deftest che-project-instructions-cap-spares-resident-text ()
  "Test a declared span survives a size cap that the rest does not.

Truncating the merged text by character count cut whatever sat at the
end, so a long file lost its last rules silently.  A declared span has to
outrank the cap or the declaration means nothing."
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "no-such-global.md" temp-dir))
         (che-project-instructions-max-chars 80))
     (with-temp-file (expand-file-name "AGENTS.md" root)
       (insert (make-string 500 ?r)
               "\n<!-- chat:resident -->\n"
               "RULE-01 must survive\n"
               "<!-- chat:end -->\n"))
     (let ((parts (che-project-instructions-partitioned b))
           (text (che-project-instructions b)))
       (should (string-match-p "RULE-01 must survive"
                               (plist-get parts :resident)))
       (should (string-match-p "project instructions truncated"
                               (plist-get parts :compactable)))
       ;; The merged form keeps it too, and puts it first.
       (should (string-match-p "RULE-01 must survive" text))
       (should (< (string-match "RULE-01 must survive" text)
                  (string-match "project instructions truncated" text)))))))

(ert-deftest che-project-instructions-unmarked-file-behaves-as-before ()
  "Test an unmarked instructions file is unchanged by the new scheme."
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "no-such-global.md" temp-dir)))
     (with-temp-file (expand-file-name "AGENTS.md" root)
       (insert "## Rules\n- one\n"))
     (let ((parts (che-project-instructions-partitioned b)))
       (should-not (plist-get parts :resident))
       (should (string-match-p "- one" (plist-get parts :compactable)))))))

(ert-deftest che-project-instructions-nil-without-files ()
  "Test no instructions are produced without any instruction files."
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "no-such-global.md" temp-dir))
         (che-project-agents-file-names '("NO_SUCH_FILE.md")))
     (should-not (che-project-instructions b)))))

(ert-deftest che-project-instruction-graph-keeps-directory-scopes ()
  "Nested AGENTS sources apply only to their own subtree."
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "no-such-global.md" temp-dir)))
     (with-temp-file (expand-file-name "AGENTS.md" root) (insert "root"))
     (with-temp-file (expand-file-name "AGENTS.md" a) (insert "nested"))
     (che-project-cache-clear)
     (let* ((graph (che-project-instruction-graph b))
            (fragments (plist-get graph :fragments))
            (inside (che-context-bundle-build
                     fragments :project-root root
                     :target-path (expand-file-name "a/b/file.el" root)))
            (sibling (che-context-bundle-build
                      fragments :project-root root
                      :target-path (expand-file-name "sibling/file.el" root))))
       (should-not (plist-member graph :schema-version))
       (should (= (length (che-context-bundle-fragments inside)) 2))
       (should (= (length (che-context-bundle-fragments sibling)) 1))
       (should (string-match-p
                "root"
                (che-context-fragment-payload
                 (car (che-context-bundle-fragments sibling)))))))))

(ert-deftest che-project-instruction-graph-loads-explicit-dependencies ()
  "A hidden JSON directive loads one attributable project-local dependency."
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "no-such-global.md" temp-dir))
         (agents-dir (expand-file-name ".agents" root)))
     (make-directory agents-dir)
     (with-temp-file (expand-file-name "rules.md" agents-dir)
       (insert "dependent rule"))
     (with-temp-file (expand-file-name "AGENTS.md" root)
       (insert "<!-- che-agents: {\"include\":[\".agents/rules.md\"]} -->\nroot"))
     (che-project-cache-clear)
     (let* ((graph (che-project-instruction-graph b))
            (fragments (plist-get graph :fragments)))
       (should (= (length fragments) 2))
       (should (= (length (plist-get graph :edges)) 1))
       (should (seq-some
                (lambda (fragment)
                  (string-match-p "dependent rule"
                                  (che-context-fragment-payload fragment)))
                fragments))
       (should-not (plist-get graph :diagnostics))))))

(ert-deftest che-project-instruction-dependency-inherits-declaring-scope ()
  "An included file cannot gain a wider scope from its own path."
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "no-such-global.md" temp-dir))
         (shared (expand-file-name ".agents/shared.md" a)))
     (make-directory (file-name-directory shared) t)
     (with-temp-file shared (insert "nested-only dependency"))
     (with-temp-file (expand-file-name "AGENTS.md" a)
       (insert "<!-- che-agents: {\"include\":[\".agents/shared.md\"]} -->\nlocal"))
     (che-project-cache-clear)
     (let* ((graph (che-project-instruction-graph b))
            (dependency
             (seq-find
              (lambda (fragment)
                (equal (che-context-fragment-source-path fragment)
                       (file-truename shared)))
              (plist-get graph :fragments))))
       (should dependency)
       (should (equal (che-context-fragment-scope-id dependency)
                      (file-name-as-directory (file-truename a))))
       (should-not
        (che-context-scope-matches-p
         (che-context-fragment-scope dependency)
         (che-context-fragment-scope-id dependency)
         (list :target-path (expand-file-name "sibling/file.el" root))))))))

(ert-deftest che-project-instruction-graph-refuses-escape-and-diagnoses-cycle ()
  "Dependencies cannot leave the project or recurse without a diagnostic."
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "no-such-global.md" temp-dir))
         (agents-dir (expand-file-name ".agents" root)))
     (make-directory agents-dir)
     (with-temp-file (expand-file-name "loop.md" agents-dir)
       (insert "<!-- che-agents: {\"include\":[\"../AGENTS.md\"]} -->\nloop"))
     (with-temp-file (expand-file-name "AGENTS.md" root)
       (insert "<!-- che-agents: {\"include\":[\".agents/loop.md\",\"../outside.md\"]} -->"))
     (che-project-cache-clear)
     (let ((diagnostics
            (plist-get (che-project-instruction-graph b) :diagnostics)))
       (should (seq-some (lambda (item)
                           (eq (plist-get item :type) 'include-refused))
                         diagnostics))
       (should (seq-some (lambda (item)
                           (eq (plist-get item :type)
                               'include-cycle-or-duplicate))
                         diagnostics))))))

(ert-deftest che-project-instruction-cache-notices-dependency-change ()
  "Dependency stamps participate in cache invalidation."
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "no-such-global.md" temp-dir))
         (dependency (expand-file-name "rules.md" root)))
     (with-temp-file dependency (insert "first dependency"))
     (with-temp-file (expand-file-name "AGENTS.md" root)
       (insert "<!-- che-agents: {\"include\":[\"rules.md\"]} -->"))
     (che-project-cache-clear)
     (should (string-match-p "first dependency" (che-project-instructions b)))
     (with-temp-file dependency (insert "second dependency"))
     (set-file-times dependency (time-add (current-time) 2))
     (should (string-match-p "second dependency"
                             (che-project-instructions b))))))

;; ------------------------------------------------------------------
;; Caching
;; ------------------------------------------------------------------
;;
;; Instructions are read once per request.  Before caching that meant
;; reading every applicable AGENTS.md off disk and re-running the resident
;; partition over 20-30KB on every single send.

(defmacro che-project-test--counting-reads (counter &rest body)
  "Run BODY with COUNTER incremented for each instructions file read."
  (declare (indent 1))
  `(let ((,counter 0))
     (cl-letf* ((real (symbol-function 'insert-file-contents))
                ((symbol-function 'insert-file-contents)
                 (lambda (file &rest args)
                   (when (string-match-p "AGENTS\\|global" file)
                     (setq ,counter (1+ ,counter)))
                   (apply real file args))))
       ,@body)))

(ert-deftest che-project-a-second-ask-does-not-read-the-files-again ()
  "The files and the parse are the expensive part; the walk is not."
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "no-such-global.md" temp-dir)))
     (with-temp-file (expand-file-name "AGENTS.md" root)
       (insert "root rules"))
     (che-project-cache-clear)
     (che-project-test--counting-reads reads
       (should (che-project-instructions b))
       (should (= 1 reads))
       (dotimes (_ 5) (che-project-instructions b))
       (should (= 1 reads))))))

(ert-deftest che-project-a-changed-file-is-noticed ()
  "A cache that serves stale rules is worse than no cache."
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "no-such-global.md" temp-dir))
         (path (expand-file-name "AGENTS.md" root)))
     (with-temp-file path (insert "first rules"))
     (che-project-cache-clear)
     (should (string-match-p "first rules" (che-project-instructions b)))
     ;; A modification time the filesystem clock can distinguish, since
     ;; two writes inside one second are what this cannot see.
     (with-temp-file path (insert "second rules"))
     (set-file-times path (time-add (current-time) 2))
     (should (string-match-p "second rules"
                             (che-project-instructions b))))))

(ert-deftest che-project-a-file-added-further-up-is-noticed ()
  "Which is why the walk that finds the files is not itself cached."
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "no-such-global.md" temp-dir)))
     (with-temp-file (expand-file-name "AGENTS.md" root)
       (insert "root rules"))
     (che-project-cache-clear)
     (should-not (string-match-p "a rules" (che-project-instructions b)))
     (with-temp-file (expand-file-name "AGENTS.md" a)
       (insert "a rules"))
     (should (string-match-p "a rules" (che-project-instructions b))))))

(ert-deftest che-project-a-removed-file-is-noticed ()
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "no-such-global.md" temp-dir))
         (path (expand-file-name "AGENTS.md" a)))
     (with-temp-file (expand-file-name "AGENTS.md" root)
       (insert "root rules"))
     (with-temp-file path (insert "a rules"))
     (che-project-cache-clear)
     (should (string-match-p "a rules" (che-project-instructions b)))
     (delete-file path)
     (should-not (string-match-p "a rules" (che-project-instructions b))))))

(ert-deftest che-project-a-changed-cap-is-not-served-the-old-answer ()
  "The cap shapes the answer and leaves no trace in the file stamps."
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "no-such-global.md" temp-dir)))
     (with-temp-file (expand-file-name "AGENTS.md" root)
       (insert (make-string 500 ?r)))
     (che-project-cache-clear)
     (let ((che-project-instructions-max-chars 100))
       (should (string-match-p "truncated" (che-project-instructions b))))
     (let ((che-project-instructions-max-chars 100000))
       (should-not (string-match-p "truncated"
                                   (che-project-instructions b)))))))

(ert-deftest che-project-two-directories-do-not-share-an-answer ()
  "Different projects, different rules."
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "no-such-global.md" temp-dir)))
     (with-temp-file (expand-file-name "AGENTS.md" root)
       (insert "root rules"))
     (with-temp-file (expand-file-name "AGENTS.md" a)
       (insert "a rules"))
     (che-project-cache-clear)
     (should-not (string-match-p "a rules" (che-project-instructions root)))
     (should (string-match-p "a rules" (che-project-instructions b))))))

(ert-deftest che-ui-project-context-keeps-project-instructions-typed ()
  "Project instructions stay attributable until request projection."
  (che-project-test--with-tree
   (let ((che-project-global-agents-file
          (expand-file-name "no-such-global.md" temp-dir)))
     (with-temp-file (expand-file-name "AGENTS.md" root)
       (insert "plain chat rules"))
     (let* ((default-directory b)
            (session (make-che-session :id "typed-project")))
       (che-session-set-working-directory session b)
       (let* ((fragments (che-ui--project-context session))
              (directories
               (seq-find (lambda (fragment)
                           (equal (che-context-fragment-source-kind fragment)
                                  'session-directories))
                         fragments))
              (instructions
               (seq-remove (lambda (fragment)
                             (equal (che-context-fragment-source-kind fragment)
                                    'session-directories))
                           fragments)))
         (should directories)
         (should (= (length instructions) 1))
         (should (eq (che-context-fragment-kind (car instructions))
                     'instruction))
         (should (string-match-p "plain chat rules"
                                 (che-context-fragment-payload
                                  (car instructions)))))))))

(ert-deftest che-context-code-optimize-terminates-without-removable-sources ()
  "Test the context optimizer stops when nothing can be removed."
  (let ((context (make-che-code-context
                  :files nil
                  :sources nil
                  :symbols nil
                  :total-tokens 100
                  :budget 10)))
    (che-context-code--optimize context)
    (should (= (che-code-context-total-tokens context) 10))))

(ert-deftest che-context-code-optimize-shrinks-dense-short-files ()
  "A file of a few dense lines must still truncate.
Line-based halving floored at ten lines, so a short file of very long
lines came out of truncation the same size and the budget loop spun on
it forever."
  (let ((context (make-che-code-context
                  :budget 100
                  :sources nil
                  :symbols nil
                  :diagnostics nil
                  :files (list (make-che-code-file-context
                                :path "dense.log"
                                :language 'text
                                :content (make-string 5000 ?x)
                                :line-range nil
                                :size 5000
                                :tokens 1250))
                  :total-tokens 1250)))
    (che-context-code--optimize context)
    (should (<= (che-code-context-total-tokens context) 100))))

(provide 'test-che-project)
;;; test-che-project.el ends here
