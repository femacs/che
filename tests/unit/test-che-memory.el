;;; test-che-memory.el --- Tests for che-memory -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-memory)
(require 'che-tool-caller)
(require 'che-event)
(require 'che-tool-forge)
(require 'che-context-budget)

(defmacro che-memory-test-with-store (&rest body)
  "Run BODY with isolated curated and structured memory files."
  `(che-test-with-temp-dir
    (let ((che-memory-file (expand-file-name "memory.md" temp-dir))
          (che-memory-directory (expand-file-name "structured/" temp-dir))
          (che-memory-automatic-enabled nil))
      ,@body)))

(defun che-memory-test--document-text ()
  "Return the raw structured document text."
  (with-temp-buffer
    (insert-file-contents (che-memory--items-file))
    (buffer-string)))

(defun che-memory-test--item (importance decay updated-at &optional count)
  "Return an in-memory memory item for arithmetic tests."
  (che-memory-item-create-record
   :id "pure" :content "a claim" :source-kind 'user :source-id "user:manual"
   :scope 'global :scope-id nil
   :importance importance :confidence 1.0 :decay decay
   :created-at updated-at :updated-at updated-at
   :recalled-at nil :recall-count (or count 0)
   :expires-at nil :sensitivity 'normal :status 'active :metadata nil))

(defconst che-memory-test--hour 3600000
  "One hour in the millisecond unit the memory contract uses.")

;; ------------------------------------------------------------------
;; Injection
;; ------------------------------------------------------------------

(ert-deftest che-memory-snippet-nil-when-missing ()
  "Test no memory section is produced without a memory file."
  (let ((che-memory-file (expand-file-name "no-such-memory.md" "/tmp")))
    (should-not (che-memory-snippet))))

(ert-deftest che-memory-snippet-reads-and-injects-content ()
  "Test memory content appears in the system prompt."
  (che-test-with-temp-dir
   (let ((che-memory-file (expand-file-name "memory.md" temp-dir)))
     (with-temp-file che-memory-file
       (insert "User prefers concise answers."))
     (let ((snippet (che-memory-snippet)))
       (should (string-match-p "concise answers" snippet)))
     (let ((prompt (che-tool-caller-build-system-prompt "Base.")))
       (should (string-match-p "Long term memory" prompt))
       (should (string-match-p "concise answers" prompt))))))

(ert-deftest che-memory-snippet-truncates-oversized-memory ()
  "Test oversized memory files are truncated with a marker."
  (che-test-with-temp-dir
   (let ((che-memory-file (expand-file-name "memory.md" temp-dir))
         (che-memory-max-chars 20))
     (with-temp-file che-memory-file
       (insert (make-string 100 ?m)))
     (let ((snippet (che-memory-snippet)))
       (should (string-match-p "memory truncated" snippet))))))

(ert-deftest che-memory-empty-file-produces-no-snippet ()
  "Test an empty or blank memory file is ignored."
  (che-test-with-temp-dir
   (let ((che-memory-file (expand-file-name "memory.md" temp-dir)))
     (with-temp-file che-memory-file
       (insert "  \n  "))
     (should-not (che-memory-snippet)))))

(ert-deftest che-memory-resident-block-is-bounded-and-ranked ()
  "Only the strongest items enter the block, and the block is capped."
  (che-memory-test-with-store
   (che-memory-add "weakest" :id "c" :importance 0.3)
   (che-memory-add "strongest" :id "a" :importance 1.0)
   (che-memory-add "middle" :id "b" :importance 0.6)
   (let ((che-memory-resident-max-items 2))
     (let ((items (che-memory-resident-items nil)))
       (should (equal '("a" "b")
                      (mapcar #'che-memory-item-id items)))))
   (let* ((che-memory-resident-max-items 12)
          (che-memory-resident-max-chars 60)
          (snippet (che-memory-snippet)))
     (should (string-match-p "strongest" snippet))
     (should-not (string-match-p "middle" snippet)))))

(ert-deftest che-memory-prompt-line-reports-tier-and-strength ()
  "An injected item states the scope, tier and strength it was chosen by."
  (che-memory-test-with-store
   (che-memory-add "a claim" :id "a" :importance 1.0 :source-id "message:m1")
   (let ((line (seq-find (lambda (candidate)
                           (string-prefix-p "- [" candidate))
                         (split-string (che-memory-snippet) "\n" t))))
     (should (string-match-p "global/resident" line))
     (should (string-match-p "strength=1.00" line))
     (should (string-match-p "source=user:message:m1" line)))))

;; ------------------------------------------------------------------
;; Durability and document shape
;; ------------------------------------------------------------------

(ert-deftest che-memory-structured-items-survive-a-reload ()
  "Structured memory is durable and retains its provenance."
  (che-memory-test-with-store
   (let ((created
          (che-memory-add "Use the repository formatter."
                           :id "format-rule"
                           :source-kind 'user
                           :source-id "message:m1"
                           :confidence 0.9)))
     (should (file-exists-p (che-memory--items-file)))
     (let ((loaded (che-memory-get (che-memory-item-id created))))
       (should (equal "Use the repository formatter."
                      (che-memory-item-content loaded)))
       (should (eq 'user (che-memory-item-source-kind loaded)))
       (should (equal "message:m1" (che-memory-item-source-id loaded)))
       (should (= 1.0 (che-memory-item-importance loaded)))
       (should (eq 'normal (che-memory-item-decay loaded)))
       (should (= 0 (che-memory-item-recall-count loaded)))
       (should-not (che-memory-item-recalled-at loaded))))))

(ert-deftest che-memory-persistence-has-one-exact-unversioned-shape ()
  "Current memory state neither writes nor accepts historical envelopes."
  (che-memory-test-with-store
   (che-memory-add "current" :id "current")
   (let* ((json-object-type 'alist)
          (json-array-type 'list)
          (json-key-type 'symbol)
          (data (json-read-file (che-memory--items-file)))
          (item (car (alist-get 'items data))))
     (should-not (assq 'schemaVersion data))
     (should-not (assq 'schemaVersion item))
     (should (equal che-memory--document-fields (mapcar #'car data)))
     (should (equal che-memory--item-fields (mapcar #'car item))))
   (with-temp-file (che-memory--items-file)
     (insert "{\"schemaVersion\":1,\"automaticEnabled\":false,\"items\":[]}"))
   (should-error (che-memory-list t))
   (with-temp-file (che-memory--items-file)
     (insert "{\"automaticEnabled\":false,\"items\":[],\"extra\":true}"))
   (should-error (che-memory-list t))))

(ert-deftest che-memory-obsolete-and-inexact-documents-are-refused-whole ()
  "A document is refused as a whole, and the error names what is required."
  (che-memory-test-with-store
   (che-memory-add "current" :id "current")
   (let ((before (che-memory-test--document-text)))
     (with-temp-file (che-memory--items-file)
       (insert (concat "{\"automaticEnabled\":false,\"items\":["
                       "{\"id\":\"old\",\"content\":\"x\",\"sourceKind\":\"user\","
                       "\"sourceId\":\"user:manual\",\"scope\":\"global\","
                       "\"scopeId\":null,\"confidence\":1.0,\"createdAt\":1,"
                       "\"updatedAt\":1,\"expiresAt\":null,\"retention\":\"permanent\","
                       "\"sensitivity\":\"normal\",\"status\":\"active\","
                       "\"metadata\":null}]}")))
     (let ((err (should-error (che-memory-list t))))
       (should (string-match-p "required" (error-message-string err))))
     (with-temp-file (che-memory--items-file)
       (insert before))
     (let* ((json-object-type 'alist)
            (json-array-type 'list)
            (json-key-type 'symbol)
            (data (json-read-file (che-memory--items-file))))
       (should (= 1 (length (alist-get 'items data))))))))

(ert-deftest che-memory-item-field-values-are-validated ()
  "Out-of-range and unknown values are refused rather than coerced."
  (che-memory-test-with-store
   (should-error (che-memory-add "x" :id "a" :importance 1.5))
   (should-error (che-memory-add "x" :id "b" :importance -0.1))
   (should-error (che-memory-add "x" :id "c" :confidence 2))
   (should-error (che-memory-add "x" :id "d" :decay 'forever))
   (should-error (che-memory-add "x" :id "e" :source-kind 'imported))
   (should-error (che-memory-add "x" :id "f" :status 'gone))
   (should-error (che-memory-add "x" :id "g" :scope 'team))
   (should-error (che-memory-add "x" :id "h" :scope 'project))
   (should-not (file-exists-p (che-memory--items-file)))))

;; ------------------------------------------------------------------
;; Derived state
;; ------------------------------------------------------------------

(ert-deftest che-memory-strength-halves-every-half-life ()
  "Recency halves per half-life of the item's decay class."
  (let* ((start 1700000000000)
         (item (che-memory-test--item 1.0 'normal start)))
    (should (< (abs (- 1.0 (che-memory-strength item start))) 0.000001))
    (should (< (abs (- 0.5 (che-memory-strength
                            item (+ start (* 336 che-memory-test--hour)))))
               0.000001))
    (should (< (abs (- 0.25 (che-memory-strength
                             item (+ start (* 672 che-memory-test--hour)))))
               0.000001))
    ;; The ephemeral class decays eight times faster than durable.
    (should (< (abs (- 0.5 (che-memory-strength
                            (che-memory-test--item 1.0 'ephemeral start)
                            (+ start (* 48 che-memory-test--hour)))))
               0.000001))))

(ert-deftest che-memory-decay-floor-keeps-old-items-above-zero ()
  "Ageing demotes an item and never reaches zero strength."
  (let* ((start 1700000000000)
         (old (+ start (* 100000 che-memory-test--hour)))
         (weak (che-memory-test--item 0.5 'ephemeral start)))
    (should (< (abs (- che-memory-decay-floor
                       (che-memory-recency weak old)))
               0.000001))
    (should (< (abs (- 0.1 (che-memory-strength weak old))) 0.000001))
    (should (eq 'dormant (che-memory-tier weak old)))
    (should (< 0.0 (che-memory-strength weak old)))))

(ert-deftest che-memory-reinforcement-is-logarithmic-and-capped ()
  "Recall history raises strength, bounded by the configured cap."
  (let* ((now 1700000000000)
         (plain (che-memory-test--item 0.5 'durable now 0))
         (once (che-memory-test--item 0.5 'durable now 1))
         (many (che-memory-test--item 0.5 'durable now 1000)))
    (should (< (abs (- 1.0 (che-memory-boost plain))) 0.000001))
    (should (> (che-memory-strength once now)
               (che-memory-strength plain now)))
    (should (< (abs (- 1.0 (che-memory-strength many now))) 0.000001))
    (should (<= (che-memory-strength many now) 1.0))))

(ert-deftest che-memory-tier-follows-status-expiry-and-strength ()
  "Status, an absolute deadline and strength each force dormancy."
  (let ((now 1700000000000))
    (should (eq 'recall (che-memory-tier
                         (che-memory-test--item 1.0 'durable now) now)))
    (let ((archived (che-memory-test--item 1.0 'durable now)))
      (setf (che-memory-item-status archived) 'archived)
      (should (eq 'dormant (che-memory-tier archived now))))
    (let ((expired (che-memory-test--item 1.0 'durable now)))
      (setf (che-memory-item-expires-at expired) (- now 1))
      (should (eq 'dormant (che-memory-tier expired now))))
    (should (eq 'dormant (che-memory-tier
                          (che-memory-test--item 0.01 'durable now) now)))))

(ert-deftest che-memory-derived-state-is-a-pure-function-of-stored-facts ()
  "The same stored facts and the same NOW give the same answer, and no file."
  (let* ((che-memory-directory (expand-file-name "nowhere/memory/"
                                                  "/tmp"))
         (start 1700000000000)
         (item (che-memory-test--item 0.8 'normal start 3))
         (strength (che-memory-strength item start)))
    (should (< (abs (- strength (che-memory-strength item start))) 0.000001))
    (should (eq (che-memory-tier item start) (che-memory-tier item start)))
    (should-not (file-exists-p che-memory-directory))
    ;; A restart recomputes the same derived values from the document.
    (che-memory-test-with-store
     (che-memory-add "a claim" :id "pure" :importance 0.8 :decay 'normal)
     (let* ((loaded (che-memory-get "pure"))
            (first (che-memory-strength loaded start))
            (second (che-memory-strength (che-memory-get "pure") start)))
       (should (< (abs (- first second)) 0.000001))))))

(ert-deftest che-memory-clock-moves-only-through-the-formula ()
  "A later NOW demotes an item, and an earlier NOW restores it."
  (let* ((start 1700000000000)
         (item (che-memory-test--item 0.5 'normal start))
         (near (+ start (* 336 che-memory-test--hour)))
         (far (+ start (* 5000 che-memory-test--hour))))
    (should (eq 'recall (che-memory-tier item near)))
    (should (eq 'dormant (che-memory-tier item far)))
    (should (eq 'recall (che-memory-tier item near)))
    (should (< (che-memory-strength item far)
               (che-memory-strength item near)))))

(ert-deftest che-memory-derived-state-is-never-persisted ()
  "Computing strength, tiers, ranking and listing writes nothing.

Injecting the resident block is the one exception, and it is a written fact
rather than a derived one: it records that those items were in front of the
run.  Its own test pins what it may and may not change."
  (che-memory-test-with-store
   (che-memory-add "a claim" :id "a")
   (che-memory-add "another claim" :id "b" :importance 0.2)
   (let ((before (che-memory-test--document-text)))
     (che-memory-strength (che-memory-get "a"))
     (che-memory-tier (che-memory-get "b"))
     (che-memory-list t)
     (che-memory-resident-items nil)
     (che-memory-rank-items (che-memory-list t) nil)
     (should (equal before (che-memory-test--document-text))))))

(ert-deftest che-memory-rank-order-is-deterministic ()
  "Order is scope specificity, then strength, then update time, then id."
  (che-memory-test-with-store
   (let ((session (che-session-create "rank")))
     (che-memory-add "global strong" :id "g1" :importance 1.0)
     (che-memory-add "global weak" :id "g2" :importance 0.4)
     (che-memory-add "session weak" :id "s1" :importance 0.4
                      :scope 'session :scope-id (che-session-id session))
     (should (equal '("s1" "g1" "g2")
                    (mapcar #'che-memory-item-id
                            (che-memory-effective-items session)))))))

;; ------------------------------------------------------------------
;; Scope, safety, capacity
;; ------------------------------------------------------------------

(ert-deftest che-memory-retrieval-enforces-session-and-project-scope ()
  "A scoped item is visible only in the session or project it names."
  (che-memory-test-with-store
   (let* ((project-a (expand-file-name "a/" temp-dir))
          (project-b (expand-file-name "b/" temp-dir))
          (session-a (che-session-create "a"))
          (session-b (che-session-create "b")))
     (make-directory project-a t)
     (make-directory project-b t)
     (che-session-set-working-directory session-a project-a)
     (che-session-set-working-directory session-b project-b)
     (che-memory-add "global" :id "global")
     (che-memory-add "project-a" :id "project"
                      :scope 'project :scope-id project-a)
     (che-memory-add "session-a" :id "session"
                      :scope 'session
                      :scope-id (che-session-id session-a))
     (should (equal '("session" "project" "global")
                    (mapcar #'che-memory-item-id
                            (che-memory-effective-items session-a))))
     (should (equal '("global")
                    (mapcar #'che-memory-item-id
                            (che-memory-effective-items session-b)))))))

(ert-deftest che-memory-sensitive-expired-and-archived-items-stay-out ()
  "Only active, current, normal, recallable memory enters a prompt."
  (che-memory-test-with-store
   (che-memory-add "normal" :id "normal")
   (che-memory-add "sensitive" :id "sensitive" :sensitivity 'sensitive)
   (che-memory-add "expired" :id "expired" :expires-at 10)
   (che-memory-add "archived" :id "archived" :status 'archived)
   (che-memory-add "faint" :id "faint" :importance 0.01)
   (let ((snippet (che-memory-snippet nil)))
     (should (string-match-p "normal" snippet))
     (should-not (string-match-p "sensitive" snippet))
     (should-not (string-match-p "expired" snippet))
     (should-not (string-match-p "archived" snippet))
     (should-not (string-match-p "faint" snippet)))
   ;; Demotion is not deletion: every one of them is still listed.
   (should (equal '("archived" "expired" "faint" "normal" "sensitive")
                  (sort (mapcar #'che-memory-item-id (che-memory-list t))
                        #'string<)))))

(ert-deftest che-memory-secret-like-content-is-refused-before-writing ()
  "Likely credentials are not left in the durable memory document."
  (che-memory-test-with-store
   (should-error
    (che-memory-add "api_key=abcdefghijklmnop" :id "credential"))
   (should-not (file-exists-p (che-memory--items-file)))))

(ert-deftest che-memory-secret-fence-is-one-shared-predicate ()
  "One predicate decides what a runtime write refuses to store."
  (should (che-memory-secret-like-p "token=abcdefghijklmnop"))
  (should (che-memory-secret-like-p "AKIAABCDEFGHIJKLMNOP"))
  (should-not (che-memory-secret-like-p "The build needs --release.")))

(ert-deftest che-memory-duplicate-content-in-one-scope-is-refused ()
  "An identical claim in the same scope is refused, not silently merged."
  (che-memory-test-with-store
   (che-memory-add "Use the formatter." :id "first")
   (should-error (che-memory-add "Use the formatter." :id "second"))
   (should-error (che-memory-add "  Use   the\nformatter. " :id "third"))
   (che-memory-add "Use the formatter." :id "other-scope"
                    :scope 'session :scope-id "s1")
   (should (= 2 (length (che-memory-list t))))))

(ert-deftest che-memory-capacity-refuses-instead-of-evicting ()
  "A write past a limit is refused and changes nothing else."
  (che-memory-test-with-store
   (let ((che-memory-max-items 2))
     (che-memory-add "first" :id "one")
     (che-memory-add "second" :id "two")
     (let ((before (che-memory-test--document-text)))
       (let ((err (should-error (che-memory-add "third" :id "three"))))
         (should (string-match-p "exceeds 2 items" (error-message-string err))))
       (should (equal before (che-memory-test--document-text)))
       (should (equal '("one" "two")
                      (sort (mapcar #'che-memory-item-id (che-memory-list t))
                            #'string<)))))))

(ert-deftest che-memory-item-metadata-and-document-caps-refuse-writes ()
  "Each capacity limit refuses on its own and names itself."
  (che-memory-test-with-store
   (let ((che-memory-max-item-chars 10))
     (let ((err (should-error (che-memory-add "0123456789abc" :id "long"))))
       (should (string-match-p "exceeds 10 characters"
                               (error-message-string err)))))
   (let ((che-memory-max-metadata-bytes 16))
     (let ((err (should-error
                 (che-memory-add "short" :id "meta"
                                  :metadata '((note . "0123456789012345"))))))
       (should (string-match-p "metadata exceeds" (error-message-string err)))))
   (let ((che-memory-max-document-bytes 200))
     (let ((err (should-error (che-memory-add "a claim" :id "doc"))))
       (should (string-match-p "document exceeds" (error-message-string err)))))
   (should-not (file-exists-p (che-memory--items-file)))))

;; ------------------------------------------------------------------
;; Automatic capture and merge
;; ------------------------------------------------------------------

(ert-deftest che-memory-merge-preserves-sources-and-delete-removes-result ()
  "Merge archives inputs, weakens nothing and leaves deletion explicit."
  (che-memory-test-with-store
   (che-memory-add "first" :id "first" :confidence 0.8 :importance 0.4
                    :decay 'durable)
   (che-memory-add "second" :id "second" :confidence 0.6 :importance 0.9
                    :decay 'ephemeral)
   (let* ((merged (che-memory-merge '("first" "second") "combined"))
          (metadata (che-memory-item-metadata merged)))
     (should (equal '("first" "second")
                    (alist-get 'mergedFrom metadata)))
     (should (eq 'user (che-memory-item-source-kind merged)))
     (should (string-prefix-p "merge:" (che-memory-item-source-id merged)))
     (should (= 0.9 (che-memory-item-importance merged)))
     (should (= 0.6 (che-memory-item-confidence merged)))
     (should (eq 'ephemeral (che-memory-item-decay merged)))
     (should (eq 'archived
                 (che-memory-item-status (che-memory-get "first"))))
     (should (che-memory-delete (che-memory-item-id merged)))
     (should-not (che-memory-get (che-memory-item-id merged))))))

(ert-deftest che-memory-cross-scope-merge-requires-a-target ()
  "Merging unrelated scopes cannot silently inherit the first item."
  (che-memory-test-with-store
   (che-memory-add "global" :id "global")
   (che-memory-add "session" :id "session"
                    :scope 'session :scope-id "s1")
   (should-error
    (che-memory-merge '("global" "session") "ambiguous"))))

;; ------------------------------------------------------------------
;; Recall, reinforcement and injection
;; ------------------------------------------------------------------

(ert-deftest che-memory-ranked-recall-reinforces-once-per-item ()
  "A ranked recall counts once per item; repeating it does not count again."
  (che-memory-test-with-store
   (let ((che-memory--reinforced (make-hash-table :test 'equal)))
     (che-memory-add "a claim about builds" :id "a")
     (let* ((now (che-memory--timestamp-ms))
            (first (che-memory-recall "claim" "ranked" nil now))
            (second (che-memory-recall "claim" "ranked" nil (+ now 1000))))
       (should (= 1 (length (car first))))
       (should (equal '("a") (cadr first)))
       (should (null (cadr second)))
       (should (= 1 (che-memory-item-recall-count (che-memory-get "a"))))
       (should (= (+ now 1000)
                  (che-memory-item-recalled-at (che-memory-get "a"))))
       (should (> (che-memory-strength (che-memory-get "a") (+ now 1000))
                  (che-memory-strength
                   (che-memory-test--item 1.0 'normal now) (+ now 1000))))))))

(ert-deftest che-memory-exhaustive-recall-reports-without-reinforcing ()
  "Exhaustive recall returns everything matching and changes nothing."
  (che-memory-test-with-store
   (let ((che-memory--reinforced (make-hash-table :test 'equal)))
     (che-memory-add "live claim" :id "live")
     (che-memory-add "faint claim" :id "faint" :importance 0.01)
     (che-memory-add "archived claim" :id "archived" :status 'archived)
     (che-memory-add "stale claim" :id "stale" :expires-at 10)
     (let* ((result (che-memory-recall "" "exhaustive"))
            (hits (car result))
            (reason (lambda (id)
                      (che-memory-hit-reason
                       (seq-find (lambda (hit)
                                   (equal id (che-memory-item-id
                                              (che-memory-hit-item hit))))
                                 hits)))))
       (should (= 4 (length hits)))
       (should (null (funcall reason "live")))
       (should (eq 'dormant (funcall reason "faint")))
       (should (eq 'status (funcall reason "archived")))
       (should (eq 'expired (funcall reason "stale")))
       (should (null (cadr result)))
       (should (= 0 (che-memory-item-recall-count (che-memory-get "live"))))
       (should-not (che-memory-item-recalled-at (che-memory-get "live")))))))

(ert-deftest che-memory-recall-withholds-sensitive-bodies ()
  "A sensitive item is reported as existing, never as text."
  (che-memory-test-with-store
   (che-memory-add "public claim" :id "public")
   (che-memory-add "private claim" :id "private" :sensitivity 'sensitive)
   (let* ((hits (car (che-memory-recall "" "exhaustive")))
          (text (che-memory-format-hits hits t)))
     (should (string-match-p "public claim" text))
     (should-not (string-match-p "private claim" text))
     (should (string-match-p "content withheld" text))
     (should (string-match-p "sensitivity" text)))))

(ert-deftest che-memory-injection-explains-every-omission ()
  "Every candidate that did not reach the prompt carries a reason."
  (che-memory-test-with-store
   (let ((session (che-session-create "injection")))
     (che-memory-add "kept claim" :id "kept")
     (che-memory-add "weak claim" :id "weak" :importance 0.01)
     (che-memory-add "secret claim" :id "secret" :sensitivity 'sensitive)
     (che-memory-add "gone claim" :id "gone" :status 'archived)
     (che-memory-add "other project" :id "other"
                      :scope 'project :scope-id "/tmp/not-this-session")
     (let ((report (che-memory-injection session)))
       (should (equal '("kept") (plist-get report :resident)))
       (should (null (plist-get report :recall)))
       (should-not (plist-get report :refused))
       (should
        (equal '(("gone" . status) ("other" . scope)
                 ("secret" . sensitivity) ("weak" . dormant))
               (sort (plist-get report :omitted)
                     (lambda (left right)
                       (string< (car left) (car right))))))
       (should (string-match-p "kept claim" (plist-get report :block)))
       (should-not (string-match-p "secret claim" (plist-get report :block)))))))

(ert-deftest che-memory-injection-reports-the-residency-budget ()
  "The item cap pushes the rest out of residency and says so."
  (che-memory-test-with-store
   (let ((che-memory-resident-max-items 1))
     (che-memory-add "first claim" :id "a" :importance 1.0)
     (che-memory-add "second claim" :id "b" :importance 0.9)
     (let ((report (che-memory-injection nil)))
       (should (= 1 (length (plist-get report :resident))))
       (should (equal '("a") (plist-get report :resident)))
       (should (null (plist-get report :omitted)))
       (should (equal '("b") (plist-get report :recall)))))))

(ert-deftest che-memory-refused-document-degrades-and-reports ()
  "A refused document leaves the curated note working and says why."
  (che-memory-test-with-store
   (with-temp-file che-memory-file
     (insert "Keep edits reversible."))
   (make-directory che-memory-directory t)
   (with-temp-file (che-memory--items-file)
     (insert "{\"automaticEnabled\":false,\"items\":[{\"id\":\"old\"}]}"))
   (let ((report (che-memory-injection nil)))
     (should (stringp (plist-get report :refused)))
     (should (string-match-p "Keep edits reversible" (plist-get report :block)))
     (should (null (plist-get report :resident)))
     (should-error (che-memory-add "new claim" :id "new")))))

(ert-deftest che-memory-resident-injection-records-time-not-use ()
  "Being injected refreshes the recall time and never the recall count."
  (che-memory-test-with-store
   (che-memory-add "kept claim" :id "kept")
   (che-memory-add "weak claim" :id "weak" :importance 0.01)
   (should-not (che-memory-item-recalled-at (che-memory-get "kept")))
   (let ((stamp (che-memory--timestamp-ms)))
     (che-memory-injection nil stamp)
     (let ((item (che-memory-get "kept")))
       (should (= stamp (che-memory-item-recalled-at item)))
       (should (= 0 (che-memory-item-recall-count item))))
     (should-not (che-memory-item-recalled-at (che-memory-get "weak"))))))

(ert-deftest che-memory-injection-is-recorded-on-the-wire ()
  "Building a prompt records what was injected and what was left out."
  (che-memory-test-with-store
   (let* ((session (che-session-create "wire"))
          (che-tool-caller-current-session session)
          (published nil))
     (che-memory-add "recorded claim" :id "a")
     (che-memory-add "weak claim" :id "weak" :importance 0.01)
     (cl-letf (((symbol-function 'che-event-publish)
                (lambda (event &optional _session)
                  (push event published)
                  (list :decision 'observe))))
       (che-tool-caller-build-system-prompt "Base."))
     (let ((event (seq-find (lambda (candidate)
                              (eq 'memory-injection
                                  (che-event-type candidate)))
                            published)))
       (should event)
       (should (equal (che-session-id session)
                      (che-event-session-id event)))
       (should (= 1 (plist-get (che-event-payload event) :resident)))
       (should (= 1 (plist-get (che-event-payload event) :omitted))))
     (should (memq 'memory-injection che-event-lifecycle-types)))))

;; ------------------------------------------------------------------
;; Tools and command
;; ------------------------------------------------------------------

(ert-deftest che-memory-tools-are-registered-with-their-effects ()
  "The three memory tools exist and declare their effects."
  (che-memory-register-tools)
  (dolist (id '(memory_write memory_recall memory_archive))
    (let ((tool (che-tool-forge-get id)))
      (should tool)
      (should (eq 'memory (che-forged-tool-owner tool)))
      (should (che-forged-tool-is-active tool))))
  (should (equal '(read)
                 (che-forged-tool-effects
                  (che-tool-forge-get 'memory_recall))))
  (should (equal '(write)
                 (che-forged-tool-effects
                  (che-tool-forge-get 'memory_write)))))

(ert-deftest che-memory-tools-write-recall-and-archive ()
  "The tool surface writes, reads back and withdraws one item."
  (che-memory-test-with-store
   (let ((che-tool-caller-current-session nil))
     (should (string-match-p
              "Wrote memory"
              (che-memory-tool-write "The build needs --release." nil "0.8" "durable")))
     (let ((item (car (che-memory-list t))))
       (should (= 0.8 (che-memory-item-importance item)))
       (should (eq 'durable (che-memory-item-decay item)))
       (should (string-match-p "release" (che-memory-tool-recall "release")))
       (should (string-match-p
                "No recallable memory item matches."
                (che-memory-tool-recall "nothing like this")))
       (should (string-match-p
                "Archived memory"
                (che-memory-tool-archive (che-memory-item-id item))))
       (should (eq 'archived
                   (che-memory-item-status (che-memory-get
                                             (che-memory-item-id item)))))
       (should (string-match-p "not recalled: status"
                               (che-memory-tool-recall
                                "release" "exhaustive")))))))

(ert-deftest che-memory-command-dispatches-subcommands ()
  "The command reports status, searches and refuses unknown subcommands."
  (che-memory-test-with-store
   (let (reported)
     (cl-letf (((symbol-function 'che-memory--report)
                (lambda (format-string &rest args)
                  (setq reported (apply #'format format-string args)))))
       (che-memory-add "A claim worth keeping." :id "a")
       (che-memory-dispatch "status")
       (should (string-match-p "Memory: 1 items" reported))
       (che-memory-dispatch "recall claim")
       (should (string-match-p "A claim worth keeping." reported))
       (che-memory-dispatch "exhaustive claim")
       (should (string-match-p "A claim worth keeping." reported))
       (che-memory-dispatch "show a")
       (should (string-match-p "user:manual" reported))
       (che-memory-dispatch "archive a")
       (should (eq 'archived (che-memory-item-status (che-memory-get "a"))))
       (che-memory-dispatch "状态")
       (should (string-match-p "Memory: 1 items" reported))
       (che-memory-dispatch "nonsense")
       (should (string-match-p "No /memory subcommand" reported))
       (che-memory-dispatch "")
       (should (string-match-p "Usage: /memory" reported))))))

;; ------------------------------------------------------------------
;; Automatic capture
;; ------------------------------------------------------------------


(ert-deftest che-memory-document-has-no-switch-field ()
  "There is no switch in the document, and an obsolete one is refused.

Recording happens while work is happening, so there is no background pass for a
switch to enable, and a document carrying one is an obsolete shape rather than a
setting to honour."
  (che-memory-test-with-store
   (che-memory-add "A claim" :id "a")
   (let* ((json-object-type 'alist)
          (json-array-type 'list)
          (json-key-type 'symbol)
          (data (json-read-file (che-memory--items-file))))
     (should (equal '(items) (mapcar #'car data))))
   (with-temp-file (che-memory--items-file)
     (insert "{\"automaticEnabled\":false,\"items\":[]}"))
   (let ((err (should-error (che-memory-list t))))
     (should (string-match-p "required" (error-message-string err))))))

(ert-deftest che-memory-tool-write-marks-a-conclusion-as-inferred ()
  "The writing tool records during work and marks its own conclusions."
  (che-memory-test-with-store
   (should (string-match-p
            "waiting for the person"
            (che-memory-tool-write "A conclusion I reached" nil nil nil
                                    "inferred")))
   (let ((item (car (che-memory-list t))))
     (should (eq 'inferred (che-memory-item-source-kind item)))
     (should-not (member (che-memory-item-id item)
                         (plist-get (che-memory-injection nil) :resident))))
   (should (string-match-p
            "Wrote memory"
            (che-memory-tool-write "Something the person told me" nil nil nil
                                    "user")))
   (let ((told (seq-find (lambda (item)
                           (equal "Something the person told me"
                                  (che-memory-item-content item)))
                         (che-memory-list t))))
     (should (eq 'user (che-memory-item-source-kind told)))
     (should (member (che-memory-item-id told)
                     (plist-get (che-memory-injection nil) :resident))))))

(provide 'test-che-memory)
;;; test-che-memory.el ends here
