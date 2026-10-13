;;; test-che-context.el --- Tests for che-context.el -*- lexical-binding: t -*-
;; Copyright (C) 2026 che contributors
;; Author: che contributors
;; Keywords: tests
;;; Commentary:
;; Unit tests for context preparation.
;;; Code:
(require 'ert)
(require 'test-helper)
(require 'che-context)
(ert-deftest che-context-prepare-messages-preserves-system-messages ()
  "Test that truncation keeps system guidance."
  (let* ((messages (list
                    (make-che-message :id "sys-1" :role :system :content "System guidance")
                    (make-che-message :id "u-1" :role :user :content (make-string 120 ?a))
                    (make-che-message :id "a-1" :role :assistant :content (make-string 120 ?b))
                    (make-che-message :id "u-2" :role :user :content "latest question")))
         (prepared (che-context-prepare-messages messages 40)))
    (should (eq (che-message-role (car prepared)) :system))
    (should (string= (che-message-content (car prepared)) "System guidance"))
    (should (string= (che-message-content (car (last prepared))) "latest question"))))
(ert-deftest che-context-prepare-messages-adds-summary-for-omitted-history ()
  "Test that omitted history is replaced by a summary message."
  (let* ((messages (list
                    (make-che-message :id "sys-1" :role :system :content "System guidance")
                    (make-che-message :id "u-1" :role :user :content "first task")
                    (make-che-message :id "a-1" :role :assistant :content "first answer")
                    (make-che-message :id "u-2" :role :user :content (make-string 180 ?x))
                    (make-che-message :id "a-2" :role :assistant :content "recent answer")))
         (prepared (che-context-prepare-messages messages 50))
         (summary (seq-find (lambda (msg)
                              (and (eq (che-message-role msg) :system)
                                   (string-match-p "Earlier conversation summary" (che-message-content msg))))
                            prepared)))
    (should summary)
    (should (string-match-p "first task" (che-message-content summary)))))
(ert-deftest che-context-summary-includes-tool-results ()
  "Test that tool outputs are mentioned in generated summaries."
  (let* ((message (make-che-message
                   :id "tool-1"
                   :role :tool
                   :content "patch applied; diff clean"
                   :metadata '(:tool-call-id "call-1")))
         (summary (che-context--summarize-message message)))
    (should (string-match-p "patch applied" summary))
    (should (string-match-p "tool" summary))))

(ert-deftest che-context-summary-includes-tool-call-names ()
  "Test that tool call names appear in message summaries."
  (let* ((message (make-che-message
                   :id "a-2"
                   :role :assistant
                   :content "done"
                   :tool-calls '((:id "call-1" :name "files_read"
                                  :arguments (("path" . "a.txt"))))))
         (summary (che-context--summarize-message message)))
    (should (string-match-p "files_read" summary))))

(ert-deftest che-context-message-tokens-counts-tool-metadata ()
  "Test token estimation accounts for tool metadata."
  (let* ((message (make-che-message
                   :id "a-3"
                   :role :assistant
                   :content ""
                   :tool-calls '((:id "call-1" :name "apply_patch"
                                  :arguments (("path" . "demo.el")))))))
    (should (> (che-context-message-tokens message) 4))))

(ert-deftest che-context-token-estimate-does-not-undercount-cjk-as-ascii ()
  "CJK text is budgeted near one character per token, not one per four."
  (should (= (che-context-count-tokens "abcd中文测试") 5)))

(ert-deftest che-context-token-estimate-preserves-exact-character-boundaries ()
  "ASCII boundaries, Unicode case folding and binary text keep exact budgets."
  (let ((case-fold-search t))
    (dolist (case (list (cons nil 0) (cons "" 0) (cons "abcd" 1)
                       (cons "abcde" 2) (cons "中文😀" 3)
                       (cons "aſbKcİd" 4)
                       (cons (unibyte-string 0 127 128 255) 3)
                       (cons (concat (make-string 200000 ?a)
                                     (make-string 20000 ?中)) 70000)))
      (should (= (cdr case) (che-context-count-tokens (car case)))))))

(ert-deftest che-context-token-estimate-preserves-input-and-match-state ()
  "Budget inspection leaves callers' text and regexp state intact."
  (let ((text (propertize "a中😀bcde" 'sample t)))
    (string-match "marker" "marker")
    (let ((before (match-data)) (copy (copy-sequence text)))
      (should (= 4 (che-context-count-tokens text)))
      (should (equal before (match-data)))
      (should (equal-including-properties copy text)))))

(defmacro che-context-test--with-argument-buffer (&rest body)
  "Run BODY with an independently owned estimator resource."
  (declare (indent 0) (debug t))
  `(let ((che-context--argument-buffer nil)
         (che-context--argument-buffer-busy nil))
     (unwind-protect (progn ,@body)
       (che-context-unload-function))))

(ert-deftest che-context-argument-budget-matches-current-wire-encoding ()
  "Nested arrays, object keys, duplicate keys and JSON settings keep wire budgets."
  (che-context-test--with-argument-buffer
    (let ((hash (make-hash-table :test 'equal)))
      (puthash "string-key" [1 "中😀" :json-false nil] hash)
      (dolist (json-encoding-pretty-print '(nil t))
        (dolist (arguments (list '((items . (1 2 "中")) (enabled . t))
                                '(("key" . "value"))
                                '((key . 1) (key . 2))
                                '(:key "中" :array [nil :json-false 3])
                                hash))
          (let* ((payload (che-llm--tool-call-payload
                           (list :id "budget-call" :name "inspect"
                                 :arguments arguments)))
                 (encoded (alist-get 'arguments (alist-get 'function payload))))
            (should (= (che-context-count-tokens encoded)
                       (che-context--argument-tokens arguments))))))
      (let ((json-false :no) (json-null :nothing))
        (let ((arguments '((flag . :no) (empty . :nothing))))
          (should (= (che-context-count-tokens (json-encode arguments))
                     (che-context--argument-tokens arguments)))))
      (should (= 0 (che-context--argument-tokens nil)))
      (should (= (che-context-count-tokens "{raw}")
                 (che-context--argument-tokens "{raw}"))))))

(ert-deftest che-context-argument-budget-does-not-trigger-buffer-close-advice ()
  "Repeated inspection leaves caller hooks intact and never closes a buffer."
  (che-context-test--with-argument-buffer
    (with-temp-buffer
      (setq-local kill-buffer-hook '(ignore))
      (let ((hooks kill-buffer-hook) (caller (current-buffer)))
        (cl-letf (((symbol-function 'kill-buffer)
                   (lambda (&rest _args) (ert-fail "Budget inspection closed a buffer"))))
          (dotimes (_ 5)
            (che-context--argument-tokens '((code . "keep exact text")))))
        (should (eq caller (current-buffer)))
        (should (equal hooks kill-buffer-hook))
        (should (= 0 (buffer-size che-context--argument-buffer)))
        (let ((owned che-context--argument-buffer))
          (che-context-unload-function)
          (should-not (buffer-live-p owned))
          (should-not che-context--argument-buffer))))))

(ert-deftest che-context-argument-budget-clears-error-and-reentrant-state ()
  "Failures and reentrant printing cannot retain arguments or leak buffers."
  (che-context-test--with-argument-buffer
    (should-error (che-context--argument-tokens (make-marker)) :type 'json-error)
    (should (= 0 (buffer-size che-context--argument-buffer)))
    (let ((printer (symbol-function 'json--print))
          (before (buffer-list)) nested nested-budget)
      (cl-letf (((symbol-function 'json--print)
                 (lambda (object)
                   (unless nested
                     (setq nested t
                           nested-budget (che-context--argument-tokens '((nested . 1)))))
                   (funcall printer object))))
        (should (= (che-context-count-tokens (json-encode '((outer . "中"))))
                   (che-context--argument-tokens '((outer . "中"))))))
      (should (= nested-budget
                 (che-context-count-tokens (json-encode '((nested . 1))))))
      (should (equal before (buffer-list)))
      (should (= 0 (buffer-size che-context--argument-buffer))))))

(ert-deftest che-context-message-tokens-counts-typed-attachments ()
  "Images and files consume budget even though compatibility text is short."
  (let* ((image-digest (make-string 64 ?a))
         (file-digest (make-string 64 ?b))
         (che-context-image-token-estimate 900)
         (image (che-content-part-create
                 :type 'image :attachment-id image-digest :name "screen.png"
                 :mime-type "image/png" :size 100 :sha256 image-digest))
         (file (che-content-part-create
                :type 'file :attachment-id file-digest :name "notes.txt"
                :mime-type "text/plain" :size 3000 :sha256 file-digest))
         (message (make-che-message
                   :role :user :content "read"
                   :content-parts
                   (list (che-content-text-part "read") image file))))
    (should (> (che-context-message-tokens message) 1900))))

(ert-deftest che-context-compaction-keeps-latest-attachment-part ()
  "Preparing an over-budget request preserves typed parts on the latest turn."
  (let* ((digest (make-string 64 ?c))
         (attachment
          (che-content-part-create
           :type 'image :attachment-id digest :name "latest.png"
           :mime-type "image/png" :size 100 :sha256 digest))
         (messages
          (list (make-che-message :role :user :content (make-string 500 ?a))
                (make-che-message :role :assistant :content (make-string 500 ?b))
                (make-che-message
                 :id "latest" :role :user :content "what is this"
                 :content-parts
                 (list (che-content-text-part "what is this") attachment))))
         (prepared (che-context-prepare-messages messages 400))
         (latest (car (last prepared))))
    (should (equal "latest" (che-message-id latest)))
    (should (eq 'image
                (che-content-part-type
                 (car (last (che-message-parts latest))))))))

(ert-deftest che-context-auto-compaction-persists-and-reuses-summary ()
  "Test over-budget preparation stores and applies a durable summary."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save nil)
         (session (make-che-session :id "compact" :model-id 'kimi))
         (messages
          (cl-loop for index from 1 to 8
                   collect
                   (make-che-message
                    :id (format "m%d" index)
                    :role (if (cl-oddp index) :user :assistant)
                    :content (format "message-%d %s"
                                     index (make-string 180 ?x))))))
    (setf (che-session-messages session) messages)
    (let ((prepared (che-context-prepare-messages messages 100 session)))
      (should-not (che-session-summaries session))
      (che-test-store-wait (lambda () (che-session-summaries session)))
      (setq prepared (che-context-prepare-messages messages 100 session))
      (should (che-session-summaries session))
      (should
       (seq-find
        (lambda (message)
          (and (eq (che-message-role message) :system)
               (string-match-p "Earlier conversation summary"
                               (che-message-content message))))
        prepared))
      (should (equal (che-message-id (car (last prepared))) "m8"))
      (should (< (length prepared) (length messages)))))))

(ert-deftest che-context-llm-compaction-persists-provider-summary ()
  "Test manual asynchronous compaction stores model-produced text."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save nil)
         (session (make-che-session :id "llm-compact" :model-id 'kimi))
         (messages
          (cl-loop for index from 1 to 6
                   collect
                   (make-che-message
                    :id (format "llm-%d" index)
                    :role (if (cl-oddp index) :user :assistant)
                    :content (make-string 160 (+ ?a index)))))
         stored)
    (setf (che-session-messages session) messages)
    (cl-letf (((symbol-function 'che-model-request-events)
               (lambda (_provider _messages callback &optional _options)
                 (funcall callback
                          (che-model-event-create
                           :type 'completed
                           :payload '(:result (:content "Durable model summary"))))
                 'handle)))
      (che-context-compact-session-with-llm
       session
       (lambda (entry) (setq stored entry))
       (lambda (message) (ert-fail message))
       80)
      (che-test-store-wait (lambda () stored)))
    (should stored)
    (should (equal (cdr (assoc 'summary stored))
                   "Durable model summary"))
    (should (equal (cdr (assoc 'kind
                               (cdr (assoc 'metadata stored))))
                   "llm")))))

(ert-deftest che-context-pre-compact-policy-can-refuse-with-an-audit-record ()
  "A refused compaction leaves history unchanged and records why."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-session-wire-enabled t)
          (che-event-blocking-types '(pre-compact))
          (che-event-failure-policies '((pre-compact . fail-closed)))
          (che-event-blocker-functions
           (list (lambda (_event)
                   '(:decision block :reason "keep full history"))))
          (session (make-che-session :id "compact-blocked" :model-id 'kimi))
          (messages
           (cl-loop for index from 1 to 8
                    collect
                    (make-che-message
                     :id (format "blocked-%d" index)
                     :role (if (cl-oddp index) :user :assistant)
                     :content (make-string 180 ?x)))))
     (setf (che-session-messages session) messages)
     (should-not (che-context-compact-session session 100))
     (should-not (che-session-summaries session))
     (let* ((records (che-session-wire-read "compact-blocked"))
            (pre (seq-find
                  (lambda (record)
                    (equal (alist-get 'kind record) "pre-compact"))
                  records)))
       (should pre)
       (should (equal "block" (alist-get 'event_decision pre)))
       (should (equal "keep full history" (alist-get 'event_reason pre)))
       (should-not
        (seq-find (lambda (record)
                    (equal (alist-get 'kind record) "post-compact"))
                  records))))))

(ert-deftest che-context-llm-compaction-refusal-never-dispatches ()
  "A pre-compact refusal reports through the callback before transport."
  (let* ((che-event-blocking-types '(pre-compact))
         (che-event-failure-policies '((pre-compact . fail-closed)))
         (che-event-blocker-functions
          (list (lambda (_event)
                  '(:decision block :reason "summary disabled"))))
         (session (make-che-session :id "llm-blocked" :model-id 'kimi))
         (messages
          (cl-loop for index from 1 to 8
                   collect
                   (make-che-message
                    :id (format "llm-blocked-%d" index)
                    :role (if (cl-oddp index) :user :assistant)
                    :content (make-string 180 ?x))))
         error)
    (setf (che-session-messages session) messages)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (lambda (&rest _args)
                 (ert-fail "blocked compaction must not dispatch"))))
      (che-context-compact-session-with-llm
       session #'ignore (lambda (message) (setq error message)) 100))
    (should (string-match-p "summary disabled" error))))

(ert-deftest che-context-a-tool-result-is-counted-as-it-is-sent ()
  "The estimate was taken from the snippet a summary would show.

Snippets cap at 120 characters, and the request carries the tool result in
full, so a 100KB result counted as 30 tokens instead of 25,000.  Measured
on a 41-message coding session the context came out 8.4x under, which is
how auto-compaction comes to sit still while the payload passes the
provider's window."
  (let* ((result (make-string 100000 ?x))
         (msg (make-che-message
               :id "tool-1"
               :role :tool
               :content result
               :metadata '(:tool-call-id "c1")))
         (counted (che-context-message-tokens msg)))
    ;; Within a hair of length/4, which is what the estimator claims to be.
    (should (> counted 24000))
    (should (< counted 26000))))

(ert-deftest che-context-tool-call-arguments-are-counted-too ()
  "Arguments go on the wire as a string, or as JSON when they are not one."
  (let* ((written (make-string 40000 ?y))
         (as-string (make-che-message
                     :id "a" :role :assistant :content ""
                     :tool-calls `((:id "c1" :name "files_write"
                                        :arguments ,written))))
         (as-data (make-che-message
                   :id "b" :role :assistant :content ""
                   :tool-calls `((:id "c1" :name "files_write"
                                      :arguments ((path . "x")
                                                  (content . ,written)))))))
    (should (> (che-context-message-tokens as-string) 9000))
    ;; The JSON form is longer, never shorter, since it adds the keys.
    (should (>= (che-context-message-tokens as-data)
                (che-context-message-tokens as-string)))))

(ert-deftest che-context-a-summary-snippet-stays-a-snippet ()
  "Counting changed; summarizing did not.

The snippet is still capped, and it no longer collapses whitespace across
a whole file to keep 120 characters of it."
  (let* ((msg (make-che-message
               :id "tool-1" :role :tool
               :content (concat "head of it"
                                (make-string 200000 ?\s)
                                "tail nobody sees")
               :metadata '(:tool-call-id "call-1")))
         (snippet (che-context--message-snippet
                   (che-message-content msg))))
    (should (<= (string-width snippet) 120))
    (should (string-prefix-p "head of it" snippet))
    (should-not (string-match-p "tail nobody sees" snippet))))

(ert-deftest che-context-window-retains-current-user-after-long-tool-work ()
  (let* ((user (make-che-message :id "current-objective" :role :user
                                 :content "Complete the real end-to-end goal"))
         (tools (cl-loop for n below 60 collect
                         (make-che-message :id (format "tool-%s" n) :role :tool
                                           :content (make-string 200 ?x))))
         (messages (cons user tools))
         (prepared (che-context-prepare-messages messages 500)))
    (should (memq user prepared))
    (should (= 1 (seq-count (lambda (message) (eq message user)) prepared)))
    (should (eq (car (last prepared)) (car (last tools))))
    (should (< (length prepared) (length messages)))))

(ert-deftest che-context-durable-summary-cannot-replace-current-user ()
  (let* ((user (make-che-message :id "current-user" :role :user :content "Actual goal"))
         (covered (make-che-message :id "covered-tool" :role :tool :content "Earlier tool result"))
         (latest (make-che-message :id "latest-tool" :role :tool :content "Latest result"))
         (entry '((id . "fixture") (summary . "Older narrow task")
                  (metadata (through-message-id . "covered-tool")))))
    (cl-letf (((symbol-function 'che-context--latest-session-summary) (lambda (_) entry))
              ((symbol-function 'che-context--summary-through-id) (lambda (_) "covered-tool"))
              ((symbol-function 'che-context--synchronize-summary-identities) #'ignore))
      (let ((prepared (che-context--apply-session-summary (list user covered latest) 'fixture)))
        (should (equal (cdr prepared) (list user latest)))
        (should (= 1 (seq-count (lambda (message) (eq message user)) prepared)))))))

(provide 'test-che-context)
;;; test-che-context.el ends here

(ert-deftest che-context-window-keeps-complete-parallel-tool-exchanges ()
  "A tight transient window cannot split calls from their replies."
  (let* ((user (make-che-message :id "goal" :role :user :content "Implement"))
         (a (make-che-message :id "calls" :role :assistant :content ""
                              :tool-calls '((:id "one" :name "read" :arguments nil)
                                            (:id "two" :name "read" :arguments nil))))
         (one (make-che-message :id "one-result" :role :tool
                                :content (make-string 2000 ?a)
                                :metadata '(:tool-call-id "one")))
         (two (make-che-message :id "two-result" :role :tool :content "small"
                                :metadata '(:tool-call-id "two")))
         (b (make-che-message :id "method" :role :assistant :content ""
                              :tool-calls '((:id "report" :name "progress_report" :arguments nil))))
         (reply (make-che-message :id "report-result" :role :tool :content "accepted"
                                  :metadata '(:tool-call-id "report")))
         (messages (list user a one two b reply)))
    (dolist (budget '(30 100 1000))
      (let* ((window (che-context--recent-window-with-summary messages budget))
             (present (mapcar #'che-message-id window)))
        (should (member "goal" present))
        (should (member "method" present))
        (should (member "report-result" present))
        (should (eq (not (null (member "calls" present)))
                    (not (null (member "one-result" present)))))
        (should (eq (not (null (member "calls" present)))
                    (not (null (member "two-result" present)))))))))


(ert-deftest che-context-digest-keeps-new-coverage-after-full-prior-summary ()
  "A saturated prior summary must not crowd out newly covered progress."
  (let* ((che-context-durable-summary-max-chars 400)
         (prior `((summary . ,(concat (make-string 500 ?x)
                                     " prior-recent-outcome"))))
         (messages (list (make-che-message :id "new-outcome" :role :tool
                                           :content "new-covered-outcome")))
         (digest (che-context-digest-for-plan
                  (list :previous prior :messages messages))))
    (should (string-match-p "new-covered-outcome" digest))
    (should (string-match-p "prior-recent-outcome" digest))
    (should (<= (length digest) che-context-durable-summary-max-chars))))

(ert-deftest che-context-digest-prefers-newest-covered-observations ()
  "A long covered prefix cannot displace its most recent result."
  (let* ((che-context-durable-summary-max-chars 400)
         (messages
          (append (cl-loop for n below 100 collect
                           (make-che-message :id (format "old-%d" n) :role :tool
                                             :content (concat "old-observation-"
                                                              (make-string 150 ?x))))
                  (list (make-che-message :id "newest" :role :tool
                                          :content "newest-covered-outcome"))))
         (digest (che-context-digest-for-plan (list :messages messages))))
    (should (string-match-p "newest-covered-outcome" digest))
    (should (<= (length digest) che-context-durable-summary-max-chars))))

(ert-deftest che-context-digest-repeated-compaction-is-local-and-bounded ()
  "Repeated local cuts retain new Unicode excerpts without model requests."
  (let ((che-context-durable-summary-max-chars 200)
        previous)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (lambda (&rest _) (ert-fail "local digest must not dispatch"))))
      (dotimes (n 4)
        (let* ((marker (format "结果%d完成" n))
               (digest (che-context-digest-for-plan
                        (list :previous previous
                              :messages (list (make-che-message
                                               :id (format "result-%d" n)
                                               :role :tool :content marker))))))
          (should (string-match-p marker digest))
          (should (<= (length digest) che-context-durable-summary-max-chars))
          (setq previous (list (cons 'summary digest))))))))


(ert-deftest che-context-digest-new-coverage-survives-publication-and-cold-read ()
  "Only committed digest coverage appears live and in a fresh owned reader."
  (che-test-with-temp-dir
   (let* ((che-context-durable-summary-max-chars 400)
          (session (che-session-create "Digest coverage" 'kimi-code "k3-256k"))
          (messages (list (make-che-message :id "prior-covered" :role :user
                                            :content "Original objective")
                          (make-che-message :id "fresh-covered" :role :assistant
                                            :content "fresh-covered-outcome"))))
     (setf (che-session-messages session) messages)
     (che-context-persist-compaction
      session (list :cut 0 :messages (list (car messages)))
      (concat (make-string 500 ?x) " retained-near-cut") "fixture")
     (che-test-store-wait (lambda () (= 1 (length (che-session-summaries session)))))
     (let* ((plan (list :cut 1 :messages (cdr messages)
                        :previous (che-context--latest-session-summary session)))
            (digest (che-context-digest-for-plan plan)))
       (che-context-persist-compaction session plan digest "automatic")
       (should (= 1 (length (che-session-summaries session))))
       (che-test-store-wait (lambda () (= 2 (length (che-session-summaries session)))))
       (let ((loaded (che-session-load (che-session-id session))))
         (should loaded)
         (should (equal digest (cdr (assq 'summary
                                         (che-context--latest-session-summary loaded)))))
         (should (string-match-p "fresh-covered-outcome" digest))
         (should (= 2 (length (che-session-messages loaded)))))))))


(ert-deftest che-context-summary-prefix-survives-new-user-input-and-cold-read ()
  "A new input appends without dropping the user retained at compaction."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "Stable summary user" 'kimi-code "k3-256k"))
          (user (make-che-message :id "retained-request" :role :user :content "Original exact request"))
          (covered (make-che-message :id "covered-result" :role :assistant :content "Covered result"))
          (tail (make-che-message :id "retained-tail" :role :assistant :content "Recent result"))
          (next (make-che-message :id "next-request" :role :user :content "Additional request"))
          (history (list user covered tail)))
     (setf (che-session-messages session) history)
     (che-context-persist-compaction session (list :cut 1 :messages (list user covered))
                                     "Observed earlier result" "automatic")
     (che-test-store-wait (lambda () (che-session-summaries session)))
     (let* ((first (che-context-prepare-messages history 1000 session))
            (prefix (che-llm--format-messages first))
            (handle (che-session-append-messages-async session (list next) nil)))
       (che-test-store-wait (lambda () (che-session-store-handle-published-p handle)))
       (let* ((loaded (che-session-load (che-session-id session)))
              (second (che-context-prepare-messages (che-session-messages loaded) 1000 loaded)))
         (should (equal (json-encode prefix)
                        (json-encode (seq-take (che-llm--format-messages second) (length prefix)))))
         (should (= 1 (seq-count (lambda (message) (equal "retained-request" (che-message-id message))) second)))
         (should (= 1 (seq-count (lambda (message) (equal "next-request" (che-message-id message))) second))))
       (dotimes (n 5)
         (let ((handle (che-session-append-messages-async
                        session (list (make-che-message :id (format "append-%d" n)
                                                        :role :user :content (format "More input %d" n))) nil)))
           (che-test-store-wait (lambda () (che-session-store-handle-published-p handle)))
           (let ((prepared (che-context-prepare-messages (che-session-messages session) 1000 session)))
             (should (equal (json-encode prefix)
                            (json-encode (seq-take (che-llm--format-messages prepared) (length prefix))))))))
       (should (= 1 (length (che-session-summaries session))))))))


(ert-deftest che-context-native-preparation-keeps-full-view-without-summary ()
  "Native preparation cannot silently move the window when compaction is disabled."
  (let* ((che-context-auto-compact nil)
         (messages (list (make-che-message :id "old" :role :user :content (make-string 2000 ?x))
                         (make-che-message :id "latest" :role :user :content "Latest")))
         (session (make-che-session :id "no-summary" :messages messages)))
    (should (equal messages (che-context-prepare-messages messages 100 session #'ignore)))
    (should-not (memq (car messages) (che-context-prepare-messages messages 100)))))

(ert-deftest che-context-summary-missing-retained-user-refuses ()
  "A broken retained anchor is not guessed or silently replaced by a newer user."
  (let* ((messages (list (make-che-message :id "covered" :role :assistant :content "old result")
                         (make-che-message :id "new-user" :role :user :content "new input")))
         (session (make-che-session :id "missing-anchor" :messages messages))
         (entry '((id . "owned-summary") (summary . "old excerpts")
                  (metadata (throughMessageId . "covered")
                            (retainedUserMessageId . "missing-user")))))
    (setf (che-session-summaries session) (list entry))
    (cl-letf (((symbol-function 'che-context--synchronize-summary-identities) #'ignore))
      (should-error (che-context--apply-session-summary messages session)))))

(ert-deftest che-context-summary-refused-publication-preserves-reason ()
  "Native preparation refuses a failed summary instead of sending a clipped view."
  (che-test-with-temp-dir
   (let* ((messages (list (make-che-message :id "old" :role :user :content (make-string 2000 ?x))
                          (make-che-message :id "new" :role :user :content "exact request")))
          (session (che-session-create "Failed summary" 'kimi-code "k3-256k"))
          (handle (che-session-store--handle-create :id "failed-summary" :status 'refused
                                                   :reason "Fixture write refusal")))
     (setf (che-session-messages session) messages)
     (cl-letf (((symbol-function 'che-context-compact-session) (lambda (&rest _) handle)))
       (let ((error (should-error (che-context-prepare-messages messages 100 session #'ignore))))
         (should (string-match-p "Fixture write refusal" (error-message-string error))))))))
