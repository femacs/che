;;; test-chat-memory.el --- Tests for chat-memory -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'chat-memory)
(require 'chat-tool-caller)
(require 'chat-event)
(require 'chat-tool-forge)
(require 'chat-context-budget)

(defmacro chat-memory-test-with-store (&rest body)
  "Run BODY with isolated curated and structured memory files."
  `(chat-test-with-temp-dir
    (let ((chat-memory-file (expand-file-name "memory.md" temp-dir))
          (chat-memory-directory (expand-file-name "structured/" temp-dir))
          (chat-memory-automatic-enabled nil))
      ,@body)))

(defun chat-memory-test--document-text ()
  "Return the raw structured document text."
  (with-temp-buffer
    (insert-file-contents (chat-memory--items-file))
    (buffer-string)))

(defun chat-memory-test--item (importance decay updated-at &optional count)
  "Return an in-memory memory item for arithmetic tests."
  (chat-memory-item-create-record
   :id "pure" :content "a claim" :source-kind 'user :source-id "user:manual"
   :scope 'global :scope-id nil
   :importance importance :confidence 1.0 :decay decay
   :created-at updated-at :updated-at updated-at
   :recalled-at nil :recall-count (or count 0)
   :expires-at nil :sensitivity 'normal :status 'active :metadata nil))

(defconst chat-memory-test--hour 3600000
  "One hour in the millisecond unit the memory contract uses.")

;; ------------------------------------------------------------------
;; Injection
;; ------------------------------------------------------------------

(ert-deftest chat-memory-snippet-nil-when-missing ()
  "Test no memory section is produced without a memory file."
  (let ((chat-memory-file (expand-file-name "no-such-memory.md" "/tmp")))
    (should-not (chat-memory-snippet))))

(ert-deftest chat-memory-snippet-reads-and-injects-content ()
  "Test memory content appears in the system prompt."
  (chat-test-with-temp-dir
   (let ((chat-memory-file (expand-file-name "memory.md" temp-dir)))
     (with-temp-file chat-memory-file
       (insert "User prefers concise answers."))
     (let ((snippet (chat-memory-snippet)))
       (should (string-match-p "concise answers" snippet)))
     (let ((prompt (chat-tool-caller-build-system-prompt "Base.")))
       (should (string-match-p "Long term memory" prompt))
       (should (string-match-p "concise answers" prompt))))))

(ert-deftest chat-memory-snippet-truncates-oversized-memory ()
  "Test oversized memory files are truncated with a marker."
  (chat-test-with-temp-dir
   (let ((chat-memory-file (expand-file-name "memory.md" temp-dir))
         (chat-memory-max-chars 20))
     (with-temp-file chat-memory-file
       (insert (make-string 100 ?m)))
     (let ((snippet (chat-memory-snippet)))
       (should (string-match-p "memory truncated" snippet))))))

(ert-deftest chat-memory-empty-file-produces-no-snippet ()
  "Test an empty or blank memory file is ignored."
  (chat-test-with-temp-dir
   (let ((chat-memory-file (expand-file-name "memory.md" temp-dir)))
     (with-temp-file chat-memory-file
       (insert "  \n  "))
     (should-not (chat-memory-snippet)))))

(ert-deftest chat-memory-resident-block-is-bounded-and-ranked ()
  "Only the strongest items enter the block, and the block is capped."
  (chat-memory-test-with-store
   (chat-memory-add "weakest" :id "c" :importance 0.3)
   (chat-memory-add "strongest" :id "a" :importance 1.0)
   (chat-memory-add "middle" :id "b" :importance 0.6)
   (let ((chat-memory-resident-max-items 2))
     (let ((items (chat-memory-resident-items nil)))
       (should (equal '("a" "b")
                      (mapcar #'chat-memory-item-id items)))))
   (let* ((chat-memory-resident-max-items 12)
          (chat-memory-resident-max-chars 60)
          (snippet (chat-memory-snippet)))
     (should (string-match-p "strongest" snippet))
     (should-not (string-match-p "middle" snippet)))))

(ert-deftest chat-memory-prompt-line-reports-tier-and-strength ()
  "An injected item states the scope, tier and strength it was chosen by."
  (chat-memory-test-with-store
   (chat-memory-add "a claim" :id "a" :importance 1.0 :source-id "message:m1")
   (let ((line (seq-find (lambda (candidate)
                           (string-prefix-p "- [" candidate))
                         (split-string (chat-memory-snippet) "\n" t))))
     (should (string-match-p "global/resident" line))
     (should (string-match-p "strength=1.00" line))
     (should (string-match-p "source=user:message:m1" line)))))

;; ------------------------------------------------------------------
;; Durability and document shape
;; ------------------------------------------------------------------

(ert-deftest chat-memory-structured-items-survive-a-reload ()
  "Structured memory is durable and retains its provenance."
  (chat-memory-test-with-store
   (let ((created
          (chat-memory-add "Use the repository formatter."
                           :id "format-rule"
                           :source-kind 'user
                           :source-id "message:m1"
                           :confidence 0.9)))
     (should (file-exists-p (chat-memory--items-file)))
     (let ((loaded (chat-memory-get (chat-memory-item-id created))))
       (should (equal "Use the repository formatter."
                      (chat-memory-item-content loaded)))
       (should (eq 'user (chat-memory-item-source-kind loaded)))
       (should (equal "message:m1" (chat-memory-item-source-id loaded)))
       (should (= 1.0 (chat-memory-item-importance loaded)))
       (should (eq 'normal (chat-memory-item-decay loaded)))
       (should (= 0 (chat-memory-item-recall-count loaded)))
       (should-not (chat-memory-item-recalled-at loaded))))))

(ert-deftest chat-memory-persistence-has-one-exact-unversioned-shape ()
  "Current memory state neither writes nor accepts historical envelopes."
  (chat-memory-test-with-store
   (chat-memory-add "current" :id "current")
   (let* ((json-object-type 'alist)
          (json-array-type 'list)
          (json-key-type 'symbol)
          (data (json-read-file (chat-memory--items-file)))
          (item (car (alist-get 'items data))))
     (should-not (assq 'schemaVersion data))
     (should-not (assq 'schemaVersion item))
     (should (equal chat-memory--document-fields (mapcar #'car data)))
     (should (equal chat-memory--item-fields (mapcar #'car item))))
   (with-temp-file (chat-memory--items-file)
     (insert "{\"schemaVersion\":1,\"automaticEnabled\":false,\"items\":[]}"))
   (should-error (chat-memory-list t))
   (with-temp-file (chat-memory--items-file)
     (insert "{\"automaticEnabled\":false,\"items\":[],\"extra\":true}"))
   (should-error (chat-memory-list t))))

(ert-deftest chat-memory-obsolete-and-inexact-documents-are-refused-whole ()
  "A document is refused as a whole, and the error names what is required."
  (chat-memory-test-with-store
   (chat-memory-add "current" :id "current")
   (let ((before (chat-memory-test--document-text)))
     (with-temp-file (chat-memory--items-file)
       (insert (concat "{\"automaticEnabled\":false,\"items\":["
                       "{\"id\":\"old\",\"content\":\"x\",\"sourceKind\":\"user\","
                       "\"sourceId\":\"user:manual\",\"scope\":\"global\","
                       "\"scopeId\":null,\"confidence\":1.0,\"createdAt\":1,"
                       "\"updatedAt\":1,\"expiresAt\":null,\"retention\":\"permanent\","
                       "\"sensitivity\":\"normal\",\"status\":\"active\","
                       "\"metadata\":null}]}")))
     (let ((err (should-error (chat-memory-list t))))
       (should (string-match-p "required" (error-message-string err))))
     (with-temp-file (chat-memory--items-file)
       (insert before))
     (let* ((json-object-type 'alist)
            (json-array-type 'list)
            (json-key-type 'symbol)
            (data (json-read-file (chat-memory--items-file))))
       (should (= 1 (length (alist-get 'items data))))))))

(ert-deftest chat-memory-item-field-values-are-validated ()
  "Out-of-range and unknown values are refused rather than coerced."
  (chat-memory-test-with-store
   (should-error (chat-memory-add "x" :id "a" :importance 1.5))
   (should-error (chat-memory-add "x" :id "b" :importance -0.1))
   (should-error (chat-memory-add "x" :id "c" :confidence 2))
   (should-error (chat-memory-add "x" :id "d" :decay 'forever))
   (should-error (chat-memory-add "x" :id "e" :source-kind 'imported))
   (should-error (chat-memory-add "x" :id "f" :status 'gone))
   (should-error (chat-memory-add "x" :id "g" :scope 'team))
   (should-error (chat-memory-add "x" :id "h" :scope 'project))
   (should-not (file-exists-p (chat-memory--items-file)))))

;; ------------------------------------------------------------------
;; Derived state
;; ------------------------------------------------------------------

(ert-deftest chat-memory-strength-halves-every-half-life ()
  "Recency halves per half-life of the item's decay class."
  (let* ((start 1700000000000)
         (item (chat-memory-test--item 1.0 'normal start)))
    (should (< (abs (- 1.0 (chat-memory-strength item start))) 0.000001))
    (should (< (abs (- 0.5 (chat-memory-strength
                            item (+ start (* 336 chat-memory-test--hour)))))
               0.000001))
    (should (< (abs (- 0.25 (chat-memory-strength
                             item (+ start (* 672 chat-memory-test--hour)))))
               0.000001))
    ;; The ephemeral class decays eight times faster than durable.
    (should (< (abs (- 0.5 (chat-memory-strength
                            (chat-memory-test--item 1.0 'ephemeral start)
                            (+ start (* 48 chat-memory-test--hour)))))
               0.000001))))

(ert-deftest chat-memory-decay-floor-keeps-old-items-above-zero ()
  "Ageing demotes an item and never reaches zero strength."
  (let* ((start 1700000000000)
         (old (+ start (* 100000 chat-memory-test--hour)))
         (weak (chat-memory-test--item 0.5 'ephemeral start)))
    (should (< (abs (- chat-memory-decay-floor
                       (chat-memory-recency weak old)))
               0.000001))
    (should (< (abs (- 0.1 (chat-memory-strength weak old))) 0.000001))
    (should (eq 'dormant (chat-memory-tier weak old)))
    (should (< 0.0 (chat-memory-strength weak old)))))

(ert-deftest chat-memory-reinforcement-is-logarithmic-and-capped ()
  "Recall history raises strength, bounded by the configured cap."
  (let* ((now 1700000000000)
         (plain (chat-memory-test--item 0.5 'durable now 0))
         (once (chat-memory-test--item 0.5 'durable now 1))
         (many (chat-memory-test--item 0.5 'durable now 1000)))
    (should (< (abs (- 1.0 (chat-memory-boost plain))) 0.000001))
    (should (> (chat-memory-strength once now)
               (chat-memory-strength plain now)))
    (should (< (abs (- 1.0 (chat-memory-strength many now))) 0.000001))
    (should (<= (chat-memory-strength many now) 1.0))))

(ert-deftest chat-memory-tier-follows-status-expiry-and-strength ()
  "Status, an absolute deadline and strength each force dormancy."
  (let ((now 1700000000000))
    (should (eq 'recall (chat-memory-tier
                         (chat-memory-test--item 1.0 'durable now) now)))
    (let ((archived (chat-memory-test--item 1.0 'durable now)))
      (setf (chat-memory-item-status archived) 'archived)
      (should (eq 'dormant (chat-memory-tier archived now))))
    (let ((expired (chat-memory-test--item 1.0 'durable now)))
      (setf (chat-memory-item-expires-at expired) (- now 1))
      (should (eq 'dormant (chat-memory-tier expired now))))
    (should (eq 'dormant (chat-memory-tier
                          (chat-memory-test--item 0.01 'durable now) now)))))

(ert-deftest chat-memory-derived-state-is-a-pure-function-of-stored-facts ()
  "The same stored facts and the same NOW give the same answer, and no file."
  (let* ((chat-memory-directory (expand-file-name "nowhere/memory/"
                                                  "/tmp"))
         (start 1700000000000)
         (item (chat-memory-test--item 0.8 'normal start 3))
         (strength (chat-memory-strength item start)))
    (should (< (abs (- strength (chat-memory-strength item start))) 0.000001))
    (should (eq (chat-memory-tier item start) (chat-memory-tier item start)))
    (should-not (file-exists-p chat-memory-directory))
    ;; A restart recomputes the same derived values from the document.
    (chat-memory-test-with-store
     (chat-memory-add "a claim" :id "pure" :importance 0.8 :decay 'normal)
     (let* ((loaded (chat-memory-get "pure"))
            (first (chat-memory-strength loaded start))
            (second (chat-memory-strength (chat-memory-get "pure") start)))
       (should (< (abs (- first second)) 0.000001))))))

(ert-deftest chat-memory-clock-moves-only-through-the-formula ()
  "A later NOW demotes an item, and an earlier NOW restores it."
  (let* ((start 1700000000000)
         (item (chat-memory-test--item 0.5 'normal start))
         (near (+ start (* 336 chat-memory-test--hour)))
         (far (+ start (* 5000 chat-memory-test--hour))))
    (should (eq 'recall (chat-memory-tier item near)))
    (should (eq 'dormant (chat-memory-tier item far)))
    (should (eq 'recall (chat-memory-tier item near)))
    (should (< (chat-memory-strength item far)
               (chat-memory-strength item near)))))

(ert-deftest chat-memory-derived-state-is-never-persisted ()
  "Computing strength, tiers, ranking and listing writes nothing.

Injecting the resident block is the one exception, and it is a written fact
rather than a derived one: it records that those items were in front of the
run.  Its own test pins what it may and may not change."
  (chat-memory-test-with-store
   (chat-memory-add "a claim" :id "a")
   (chat-memory-add "another claim" :id "b" :importance 0.2)
   (let ((before (chat-memory-test--document-text)))
     (chat-memory-strength (chat-memory-get "a"))
     (chat-memory-tier (chat-memory-get "b"))
     (chat-memory-list t)
     (chat-memory-resident-items nil)
     (chat-memory-rank-items (chat-memory-list t) nil)
     (should (equal before (chat-memory-test--document-text))))))

(ert-deftest chat-memory-rank-order-is-deterministic ()
  "Order is scope specificity, then strength, then update time, then id."
  (chat-memory-test-with-store
   (let ((session (chat-session-create "rank")))
     (chat-memory-add "global strong" :id "g1" :importance 1.0)
     (chat-memory-add "global weak" :id "g2" :importance 0.4)
     (chat-memory-add "session weak" :id "s1" :importance 0.4
                      :scope 'session :scope-id (chat-session-id session))
     (should (equal '("s1" "g1" "g2")
                    (mapcar #'chat-memory-item-id
                            (chat-memory-effective-items session)))))))

;; ------------------------------------------------------------------
;; Scope, safety, capacity
;; ------------------------------------------------------------------

(ert-deftest chat-memory-retrieval-enforces-session-and-project-scope ()
  "A scoped item is visible only in the session or project it names."
  (chat-memory-test-with-store
   (let* ((project-a (expand-file-name "a/" temp-dir))
          (project-b (expand-file-name "b/" temp-dir))
          (session-a (chat-session-create "a"))
          (session-b (chat-session-create "b")))
     (make-directory project-a t)
     (make-directory project-b t)
     (chat-session-set-working-directory session-a project-a)
     (chat-session-set-working-directory session-b project-b)
     (chat-memory-add "global" :id "global")
     (chat-memory-add "project-a" :id "project"
                      :scope 'project :scope-id project-a)
     (chat-memory-add "session-a" :id "session"
                      :scope 'session
                      :scope-id (chat-session-id session-a))
     (should (equal '("session" "project" "global")
                    (mapcar #'chat-memory-item-id
                            (chat-memory-effective-items session-a))))
     (should (equal '("global")
                    (mapcar #'chat-memory-item-id
                            (chat-memory-effective-items session-b)))))))

(ert-deftest chat-memory-sensitive-expired-and-archived-items-stay-out ()
  "Only active, current, normal, recallable memory enters a prompt."
  (chat-memory-test-with-store
   (chat-memory-add "normal" :id "normal")
   (chat-memory-add "sensitive" :id "sensitive" :sensitivity 'sensitive)
   (chat-memory-add "expired" :id "expired" :expires-at 10)
   (chat-memory-add "archived" :id "archived" :status 'archived)
   (chat-memory-add "faint" :id "faint" :importance 0.01)
   (let ((snippet (chat-memory-snippet nil)))
     (should (string-match-p "normal" snippet))
     (should-not (string-match-p "sensitive" snippet))
     (should-not (string-match-p "expired" snippet))
     (should-not (string-match-p "archived" snippet))
     (should-not (string-match-p "faint" snippet)))
   ;; Demotion is not deletion: every one of them is still listed.
   (should (equal '("archived" "expired" "faint" "normal" "sensitive")
                  (sort (mapcar #'chat-memory-item-id (chat-memory-list t))
                        #'string<)))))

(ert-deftest chat-memory-secret-like-content-is-refused-before-writing ()
  "Likely credentials are not left in the durable memory document."
  (chat-memory-test-with-store
   (should-error
    (chat-memory-add "api_key=abcdefghijklmnop" :id "credential"))
   (should-not (file-exists-p (chat-memory--items-file)))))

(ert-deftest chat-memory-secret-fence-is-one-shared-predicate ()
  "One predicate decides what a runtime write refuses to store."
  (should (chat-memory-secret-like-p "token=abcdefghijklmnop"))
  (should (chat-memory-secret-like-p "AKIAABCDEFGHIJKLMNOP"))
  (should-not (chat-memory-secret-like-p "The build needs --release.")))

(ert-deftest chat-memory-duplicate-content-in-one-scope-is-refused ()
  "An identical claim in the same scope is refused, not silently merged."
  (chat-memory-test-with-store
   (chat-memory-add "Use the formatter." :id "first")
   (should-error (chat-memory-add "Use the formatter." :id "second"))
   (should-error (chat-memory-add "  Use   the\nformatter. " :id "third"))
   (chat-memory-add "Use the formatter." :id "other-scope"
                    :scope 'session :scope-id "s1")
   (should (= 2 (length (chat-memory-list t))))))

(ert-deftest chat-memory-capacity-refuses-instead-of-evicting ()
  "A write past a limit is refused and changes nothing else."
  (chat-memory-test-with-store
   (let ((chat-memory-max-items 2))
     (chat-memory-add "first" :id "one")
     (chat-memory-add "second" :id "two")
     (let ((before (chat-memory-test--document-text)))
       (let ((err (should-error (chat-memory-add "third" :id "three"))))
         (should (string-match-p "exceeds 2 items" (error-message-string err))))
       (should (equal before (chat-memory-test--document-text)))
       (should (equal '("one" "two")
                      (sort (mapcar #'chat-memory-item-id (chat-memory-list t))
                            #'string<)))))))

(ert-deftest chat-memory-item-metadata-and-document-caps-refuse-writes ()
  "Each capacity limit refuses on its own and names itself."
  (chat-memory-test-with-store
   (let ((chat-memory-max-item-chars 10))
     (let ((err (should-error (chat-memory-add "0123456789abc" :id "long"))))
       (should (string-match-p "exceeds 10 characters"
                               (error-message-string err)))))
   (let ((chat-memory-max-metadata-bytes 16))
     (let ((err (should-error
                 (chat-memory-add "short" :id "meta"
                                  :metadata '((note . "0123456789012345"))))))
       (should (string-match-p "metadata exceeds" (error-message-string err)))))
   (let ((chat-memory-max-document-bytes 200))
     (let ((err (should-error (chat-memory-add "a claim" :id "doc"))))
       (should (string-match-p "document exceeds" (error-message-string err)))))
   (should-not (file-exists-p (chat-memory--items-file)))))

;; ------------------------------------------------------------------
;; Automatic capture and merge
;; ------------------------------------------------------------------

(ert-deftest chat-memory-merge-preserves-sources-and-delete-removes-result ()
  "Merge archives inputs, weakens nothing and leaves deletion explicit."
  (chat-memory-test-with-store
   (chat-memory-add "first" :id "first" :confidence 0.8 :importance 0.4
                    :decay 'durable)
   (chat-memory-add "second" :id "second" :confidence 0.6 :importance 0.9
                    :decay 'ephemeral)
   (let* ((merged (chat-memory-merge '("first" "second") "combined"))
          (metadata (chat-memory-item-metadata merged)))
     (should (equal '("first" "second")
                    (alist-get 'mergedFrom metadata)))
     (should (eq 'user (chat-memory-item-source-kind merged)))
     (should (string-prefix-p "merge:" (chat-memory-item-source-id merged)))
     (should (= 0.9 (chat-memory-item-importance merged)))
     (should (= 0.6 (chat-memory-item-confidence merged)))
     (should (eq 'ephemeral (chat-memory-item-decay merged)))
     (should (eq 'archived
                 (chat-memory-item-status (chat-memory-get "first"))))
     (should (chat-memory-delete (chat-memory-item-id merged)))
     (should-not (chat-memory-get (chat-memory-item-id merged))))))

(ert-deftest chat-memory-cross-scope-merge-requires-a-target ()
  "Merging unrelated scopes cannot silently inherit the first item."
  (chat-memory-test-with-store
   (chat-memory-add "global" :id "global")
   (chat-memory-add "session" :id "session"
                    :scope 'session :scope-id "s1")
   (should-error
    (chat-memory-merge '("global" "session") "ambiguous"))))

;; ------------------------------------------------------------------
;; Recall, reinforcement and injection
;; ------------------------------------------------------------------

(ert-deftest chat-memory-ranked-recall-reinforces-once-per-item ()
  "A ranked recall counts once per item; repeating it does not count again."
  (chat-memory-test-with-store
   (let ((chat-memory--reinforced (make-hash-table :test 'equal)))
     (chat-memory-add "a claim about builds" :id "a")
     (let* ((now (chat-memory--timestamp-ms))
            (first (chat-memory-recall "claim" "ranked" nil now))
            (second (chat-memory-recall "claim" "ranked" nil (+ now 1000))))
       (should (= 1 (length (car first))))
       (should (equal '("a") (cadr first)))
       (should (null (cadr second)))
       (should (= 1 (chat-memory-item-recall-count (chat-memory-get "a"))))
       (should (= (+ now 1000)
                  (chat-memory-item-recalled-at (chat-memory-get "a"))))
       (should (> (chat-memory-strength (chat-memory-get "a") (+ now 1000))
                  (chat-memory-strength
                   (chat-memory-test--item 1.0 'normal now) (+ now 1000))))))))

(ert-deftest chat-memory-exhaustive-recall-reports-without-reinforcing ()
  "Exhaustive recall returns everything matching and changes nothing."
  (chat-memory-test-with-store
   (let ((chat-memory--reinforced (make-hash-table :test 'equal)))
     (chat-memory-add "live claim" :id "live")
     (chat-memory-add "faint claim" :id "faint" :importance 0.01)
     (chat-memory-add "archived claim" :id "archived" :status 'archived)
     (chat-memory-add "stale claim" :id "stale" :expires-at 10)
     (let* ((result (chat-memory-recall "" "exhaustive"))
            (hits (car result))
            (reason (lambda (id)
                      (chat-memory-hit-reason
                       (seq-find (lambda (hit)
                                   (equal id (chat-memory-item-id
                                              (chat-memory-hit-item hit))))
                                 hits)))))
       (should (= 4 (length hits)))
       (should (null (funcall reason "live")))
       (should (eq 'dormant (funcall reason "faint")))
       (should (eq 'status (funcall reason "archived")))
       (should (eq 'expired (funcall reason "stale")))
       (should (null (cadr result)))
       (should (= 0 (chat-memory-item-recall-count (chat-memory-get "live"))))
       (should-not (chat-memory-item-recalled-at (chat-memory-get "live")))))))

(ert-deftest chat-memory-recall-withholds-sensitive-bodies ()
  "A sensitive item is reported as existing, never as text."
  (chat-memory-test-with-store
   (chat-memory-add "public claim" :id "public")
   (chat-memory-add "private claim" :id "private" :sensitivity 'sensitive)
   (let* ((hits (car (chat-memory-recall "" "exhaustive")))
          (text (chat-memory-format-hits hits t)))
     (should (string-match-p "public claim" text))
     (should-not (string-match-p "private claim" text))
     (should (string-match-p "content withheld" text))
     (should (string-match-p "sensitivity" text)))))

(ert-deftest chat-memory-injection-explains-every-omission ()
  "Every candidate that did not reach the prompt carries a reason."
  (chat-memory-test-with-store
   (let ((session (chat-session-create "injection")))
     (chat-memory-add "kept claim" :id "kept")
     (chat-memory-add "weak claim" :id "weak" :importance 0.01)
     (chat-memory-add "secret claim" :id "secret" :sensitivity 'sensitive)
     (chat-memory-add "gone claim" :id "gone" :status 'archived)
     (chat-memory-add "other project" :id "other"
                      :scope 'project :scope-id "/tmp/not-this-session")
     (let ((report (chat-memory-injection session)))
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

(ert-deftest chat-memory-injection-reports-the-residency-budget ()
  "The item cap pushes the rest out of residency and says so."
  (chat-memory-test-with-store
   (let ((chat-memory-resident-max-items 1))
     (chat-memory-add "first claim" :id "a" :importance 1.0)
     (chat-memory-add "second claim" :id "b" :importance 0.9)
     (let ((report (chat-memory-injection nil)))
       (should (= 1 (length (plist-get report :resident))))
       (should (equal '("a") (plist-get report :resident)))
       (should (null (plist-get report :omitted)))
       (should (equal '("b") (plist-get report :recall)))))))

(ert-deftest chat-memory-refused-document-degrades-and-reports ()
  "A refused document leaves the curated note working and says why."
  (chat-memory-test-with-store
   (with-temp-file chat-memory-file
     (insert "Keep edits reversible."))
   (make-directory chat-memory-directory t)
   (with-temp-file (chat-memory--items-file)
     (insert "{\"automaticEnabled\":false,\"items\":[{\"id\":\"old\"}]}"))
   (let ((report (chat-memory-injection nil)))
     (should (stringp (plist-get report :refused)))
     (should (string-match-p "Keep edits reversible" (plist-get report :block)))
     (should (null (plist-get report :resident)))
     (should-error (chat-memory-add "new claim" :id "new")))))

(ert-deftest chat-memory-resident-injection-records-time-not-use ()
  "Being injected refreshes the recall time and never the recall count."
  (chat-memory-test-with-store
   (chat-memory-add "kept claim" :id "kept")
   (chat-memory-add "weak claim" :id "weak" :importance 0.01)
   (should-not (chat-memory-item-recalled-at (chat-memory-get "kept")))
   (let ((stamp (chat-memory--timestamp-ms)))
     (chat-memory-injection nil stamp)
     (let ((item (chat-memory-get "kept")))
       (should (= stamp (chat-memory-item-recalled-at item)))
       (should (= 0 (chat-memory-item-recall-count item))))
     (should-not (chat-memory-item-recalled-at (chat-memory-get "weak"))))))

(ert-deftest chat-memory-injection-is-recorded-on-the-wire ()
  "Building a prompt records what was injected and what was left out."
  (chat-memory-test-with-store
   (let* ((session (chat-session-create "wire"))
          (chat-tool-caller-current-session session)
          (published nil))
     (chat-memory-add "recorded claim" :id "a")
     (chat-memory-add "weak claim" :id "weak" :importance 0.01)
     (cl-letf (((symbol-function 'chat-event-publish)
                (lambda (event)
                  (push event published)
                  (list :decision 'observe))))
       (chat-tool-caller-build-system-prompt "Base."))
     (let ((event (seq-find (lambda (candidate)
                              (eq 'memory-injection
                                  (chat-event-type candidate)))
                            published)))
       (should event)
       (should (equal (chat-session-id session)
                      (chat-event-session-id event)))
       (should (= 1 (plist-get (chat-event-payload event) :resident)))
       (should (= 1 (plist-get (chat-event-payload event) :omitted))))
     (should (memq 'memory-injection chat-event-lifecycle-types)))))

;; ------------------------------------------------------------------
;; Tools and command
;; ------------------------------------------------------------------

(ert-deftest chat-memory-tools-are-registered-with-their-effects ()
  "The three memory tools exist and declare their effects."
  (chat-memory-register-tools)
  (dolist (id '(memory_write memory_recall memory_archive))
    (let ((tool (chat-tool-forge-get id)))
      (should tool)
      (should (eq 'memory (chat-forged-tool-owner tool)))
      (should (chat-forged-tool-is-active tool))))
  (should (equal '(read)
                 (chat-forged-tool-effects
                  (chat-tool-forge-get 'memory_recall))))
  (should (equal '(write)
                 (chat-forged-tool-effects
                  (chat-tool-forge-get 'memory_write)))))

(ert-deftest chat-memory-tools-write-recall-and-archive ()
  "The tool surface writes, reads back and withdraws one item."
  (chat-memory-test-with-store
   (let ((chat-tool-caller-current-session nil))
     (should (string-match-p
              "Wrote memory"
              (chat-memory-tool-write "The build needs --release." nil "0.8" "durable")))
     (let ((item (car (chat-memory-list t))))
       (should (= 0.8 (chat-memory-item-importance item)))
       (should (eq 'durable (chat-memory-item-decay item)))
       (should (string-match-p "release" (chat-memory-tool-recall "release")))
       (should (string-match-p
                "No recallable memory item matches."
                (chat-memory-tool-recall "nothing like this")))
       (should (string-match-p
                "Archived memory"
                (chat-memory-tool-archive (chat-memory-item-id item))))
       (should (eq 'archived
                   (chat-memory-item-status (chat-memory-get
                                             (chat-memory-item-id item)))))
       (should (string-match-p "not recalled: status"
                               (chat-memory-tool-recall
                                "release" "exhaustive")))))))

(ert-deftest chat-memory-command-dispatches-subcommands ()
  "The command reports status, searches and refuses unknown subcommands."
  (chat-memory-test-with-store
   (let (reported)
     (cl-letf (((symbol-function 'chat-memory--report)
                (lambda (format-string &rest args)
                  (setq reported (apply #'format format-string args)))))
       (chat-memory-add "A claim worth keeping." :id "a")
       (chat-memory-dispatch "status")
       (should (string-match-p "Memory: 1 items" reported))
       (chat-memory-dispatch "recall claim")
       (should (string-match-p "A claim worth keeping." reported))
       (chat-memory-dispatch "exhaustive claim")
       (should (string-match-p "A claim worth keeping." reported))
       (chat-memory-dispatch "show a")
       (should (string-match-p "user:manual" reported))
       (chat-memory-dispatch "archive a")
       (should (eq 'archived (chat-memory-item-status (chat-memory-get "a"))))
       (chat-memory-dispatch "状态")
       (should (string-match-p "Memory: 1 items" reported))
       (chat-memory-dispatch "nonsense")
       (should (string-match-p "No /memory subcommand" reported))
       (chat-memory-dispatch "")
       (should (string-match-p "Usage: /memory" reported))))))

;; ------------------------------------------------------------------
;; Automatic capture
;; ------------------------------------------------------------------


(ert-deftest chat-memory-document-has-no-switch-field ()
  "There is no switch in the document, and an obsolete one is refused.

Recording happens while work is happening, so there is no background pass for a
switch to enable, and a document carrying one is an obsolete shape rather than a
setting to honour."
  (chat-memory-test-with-store
   (chat-memory-add "A claim" :id "a")
   (let* ((json-object-type 'alist)
          (json-array-type 'list)
          (json-key-type 'symbol)
          (data (json-read-file (chat-memory--items-file))))
     (should (equal '(items) (mapcar #'car data))))
   (with-temp-file (chat-memory--items-file)
     (insert "{\"automaticEnabled\":false,\"items\":[]}"))
   (let ((err (should-error (chat-memory-list t))))
     (should (string-match-p "required" (error-message-string err))))))

(ert-deftest chat-memory-tool-write-marks-a-conclusion-as-inferred ()
  "The writing tool records during work and marks its own conclusions."
  (chat-memory-test-with-store
   (should (string-match-p
            "waiting for the person"
            (chat-memory-tool-write "A conclusion I reached" nil nil nil
                                    "inferred")))
   (let ((item (car (chat-memory-list t))))
     (should (eq 'inferred (chat-memory-item-source-kind item)))
     (should-not (member (chat-memory-item-id item)
                         (plist-get (chat-memory-injection nil) :resident))))
   (should (string-match-p
            "Wrote memory"
            (chat-memory-tool-write "Something the person told me" nil nil nil
                                    "user")))
   (let ((told (seq-find (lambda (item)
                           (equal "Something the person told me"
                                  (chat-memory-item-content item)))
                         (chat-memory-list t))))
     (should (eq 'user (chat-memory-item-source-kind told)))
     (should (member (chat-memory-item-id told)
                     (plist-get (chat-memory-injection nil) :resident))))))

(provide 'test-chat-memory)
;;; test-chat-memory.el ends here
