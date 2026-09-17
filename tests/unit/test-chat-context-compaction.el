;;; test-chat-context-compaction.el --- Compaction and overflow recovery -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; Author: chat.el contributors
;; Keywords: tests

;;; Commentary:

;; Two mechanisms share this file because they are two halves of one contract:
;; a compaction that runs while there is still room, and a recovery that runs
;; after the provider has already refused the request for being too large.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'chat-context)
(require 'chat-agent-compaction)
(require 'chat-files)
(require 'chat-tool-caller)
(require 'chat-work-target)

(defvar chat-context-compaction-test--serial 0
  "Counter keeping each test session's id its own.

An automatic compaction is refused while another is in flight for the same
session, so two tests sharing an id would share that guard and one of them
would see nothing happen."
  )

(defun chat-context-compaction-test--session (count &optional prefix)
  "Return a session of COUNT messages, sized to be compactable."
  (let ((session (make-chat-session
                  :id (format "%s-session-%d" (or prefix "compact")
                              (cl-incf chat-context-compaction-test--serial))
                  :model-id 'kimi-code
                  :model-name "k3-256k")))
    (setf (chat-session-messages session)
          (cl-loop for index from 1 to count
                   collect
                   (make-chat-message
                    :id (format "%s-%d" (or prefix "m") index)
                    :role (if (cl-oddp index) :user :assistant)
                    :content (format "message %d %s" index
                                     (make-string 400 (+ ?a (% index 26)))))))
    session))

(defun chat-context-compaction-test--summaries (session)
  "Return SESSION's durable summary records."
  (chat-session-summaries session))

(defun chat-context-compaction-test--latest-summary (session)
  "Return the text of SESSION's latest durable summary."
  (let ((entry (car (last (chat-context-compaction-test--summaries session)))))
    (and entry (cdr (assoc 'summary entry)))))

;; ------------------------------------------------------------------
;; What a summarizer is given
;; ------------------------------------------------------------------

(ert-deftest chat-context-summarization-source-prefers-the-real-messages ()
  "A summarizer that can be sent the real text is sent the real text.

That is the whole difference between a summary that keeps a file path and one
that keeps the shape of a file path."
  (let* ((messages (list (make-chat-message :id "u-1" :role :user
                                            :content "keep exact path src/app.el:42")
                         (make-chat-message :id "a-1" :role :assistant
                                            :content "noted")))
         (input (chat-context--summarization-source messages 200000)))
    (should (eq (cdr input) 'messages))
    (should (string-match-p "src/app\\.el:42" (car input)))
    (should (string-match-p "\\[user\\]" (car input)))))

(ert-deftest chat-context-summarization-source-degrades-when-it-cannot-fit ()
  "A segment larger than the summarization share falls back to its digest.

The summarization request shares the window with every other request, so an
input that would overflow it is exactly the case this bound exists for."
  (let* ((messages (cl-loop for index from 1 to 40
                            collect (make-chat-message
                                     :id (format "big-%d" index) :role :user
                                     :content (concat "UNIQUE-MARKER "
                                                      (make-string 2000 ?x)))))
         (input (chat-context--summarization-source messages 1000)))
    (should (eq (cdr input) 'digest))
    ;; The digest is one snippet per message, so it fits where the real text
    ;; does not, and it still names what happened.
    (should (< (length (car input)) 5000))
    (should (string-match-p "user:" (car input)))
    (should-not (string-match-p (make-string 2000 ?x) (car input)))))

(ert-deftest chat-context-summarization-request-keeps-the-system-prompt-and-history ()
  "Compaction adds a summary; it does not rewrite the conversation.

The base system prompt and every recorded message are the session's, and a
compaction that edited them would make the transcript disagree with what the
model was told."
  (let* ((chat-session-auto-save nil)
         (session (chat-context-compaction-test--session 8))
         (before (copy-tree (chat-session-messages session)))
         (request nil)
         (request-options nil)
         (stub (lambda (_provider messages callback &optional options)
                 (setq request messages
                       request-options options)
                 (funcall callback
                          (chat-model-event-create
                           :type 'completed
                           :payload (list :result
                                          (list :content "## Goal\nship it"))))
                 'handle)))
    (cl-letf (((symbol-function 'chat-model-request-events) stub))
      (chat-context-compact-session-with-llm session #'ignore #'ert-fail 2000))
    ;; The request carries the fixed system instruction and the real text.
    (should (eq :system (chat-message-role (car request))))
    (dolist (section chat-context-summary-sections)
      (should (string-match-p (regexp-quote (format "## %s" section))
                              (chat-message-content (car request)))))
    (should (string-match-p "message 1" (chat-message-content (cadr request))))
    (should (eq (plist-get request-options :connection-session) session))
    ;; Nothing in the conversation itself moved.
    (should (equal before (chat-session-messages session)))
    (should (equal "## Goal\nship it"
                   (chat-context-compaction-test--latest-summary session)))))

(ert-deftest chat-context-summarization-request-carries-the-previous-summary ()
  "A second compaction updates the previous summary instead of re-digesting it."
  (let* ((chat-session-auto-save nil)
         (session (chat-context-compaction-test--session 6))
         (requests nil))
    (cl-flet ((answer ()
                (lambda (_provider messages callback &optional _options)
                  (push messages requests)
                  (funcall callback
                           (chat-model-event-create
                            :type 'completed
                            :payload (list :result (list :content "Summary one"))))
                  'handle)))
      (cl-letf (((symbol-function 'chat-model-request-events) (answer)))
        (chat-context-compact-session-with-llm session #'ignore #'ert-fail 900)
        (setf (chat-session-messages session)
              (append (chat-session-messages session)
                      (cl-loop for index from 9 to 14
                               collect (make-chat-message
                                        :id (format "m-%d" index)
                                        :role :user
                                        :content (format "later message %d %s"
                                                         index
                                                         (make-string 400 ?z))))))
        (chat-context-compact-session-with-llm session #'ignore #'ert-fail 900)))
    (should (= (length requests) 2))
    (let ((second (chat-message-content (cadr (car requests)))))
      (should (string-match-p "<previous-summary>" second))
      (should (string-match-p "Summary one" second)))))

;; ------------------------------------------------------------------
;; Automatic compaction at the threshold
;; ------------------------------------------------------------------

(ert-deftest chat-context-auto-compaction-summarizes-with-the-model ()
  "Crossing the ratio starts one model compaction and records the outcome."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-session-auto-save nil)
          (chat-context-auto-summary 'model)
          (session (chat-context-compaction-test--session 6))
          events)
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (_provider _messages callback &optional _options)
                  (funcall callback
                           (chat-model-event-create
                            :type 'completed
                            :payload (list :result (list :content "Auto summary"))))
                  'handle))
               ((symbol-function 'chat-event-emit)
                (lambda (type &rest arguments)
                  (push (cons type arguments) events))))
       (chat-context-maybe-auto-compact session 900 (list :should-compact t))
       (should (equal "Auto summary"
                      (chat-context-compaction-test--latest-summary session)))
       (should-not (chat-context-auto-compaction-running-p session))
       (should (eq 'compaction (car (car events))))))))

(ert-deftest chat-context-auto-compaction-does-nothing-below-the-threshold ()
  "A session with room is left alone; nothing is spent on it."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-context-compaction-test--session 6))
          called)
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (&rest _) (setq called t) 'handle)))
       (chat-context-maybe-auto-compact session 900 (list :should-compact nil))
       (should-not called)
       (should-not (chat-context-compaction-test--summaries session))))))

(ert-deftest chat-context-auto-compaction-runs-one-at-a-time ()
  "A second request while one is in flight is refused, not queued."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-session-auto-save nil)
          (session (chat-context-compaction-test--session 6))
          starts)
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (&rest _) (push 'started starts) 'handle)))
       (chat-context-maybe-auto-compact session 900 (list :should-compact t))
       (chat-context-maybe-auto-compact session 900 (list :should-compact t))
       (should (= (length starts) 1))
       (should (chat-context-auto-compaction-running-p session))))))

(ert-deftest chat-context-auto-compaction-failure-leaves-the-turn-alone ()
  "A model compaction that fails reports; it does not raise or wedge."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-session-auto-save nil)
          (session (chat-context-compaction-test--session 6))
          events)
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (_provider _messages callback &optional _options)
                  (funcall callback
                           (chat-model-event-create
                            :type 'error
                            :payload (list :message "provider is down")))
                  'handle))
               ((symbol-function 'chat-event-emit)
                (lambda (type &rest arguments) (push (cons type arguments) events))))
       (chat-context-maybe-auto-compact session 900 (list :should-compact t))
       ;; The attempt is over, the marker is clear, and the request builder's
       ;; deterministic digest is still what protects the next turn.
       (should-not (chat-context-auto-compaction-running-p session))
       (should (eq 'compaction (car (car events))))))))

;; ------------------------------------------------------------------
;; Overflow: detection, dump, recovery
;; ------------------------------------------------------------------

(ert-deftest chat-context-overflow-error-is-recognized ()
  "The provider errors that mean too large are recognized, others are not."
  (dolist (message '("Prompt is too long: 269432 tokens > 262144 maximum"
                     "This model's maximum context length is 128000 tokens"
                     "input length and `max_tokens` exceed context limit"
                     "Request exceeds the context window, reduce the length"))
    (should (chat-context-overflow-error-p message)))
  (dolist (message '("Provider stream error"
                     "connect timed out"
                     "Permission denied for that path"
                     "Tool error: file not found"))
    (should-not (chat-context-overflow-error-p message))
    (should-not (chat-context-overflow-error-p nil))))

(ert-deftest chat-context-dump-writes-the-dropped-conversation ()
  "The dump holds the conversation, labelled by role, where tools can read it."
  (chat-test-with-temp-dir
   (let* ((chat-scratch-directory (expand-file-name "scratch/" temp-dir))
          (session (chat-context-compaction-test--session 4 "dump"))
          (messages (cl-subseq (chat-session-messages session) 0 2))
          (path (chat-context-dump-messages session messages)))
     (should (file-exists-p path))
     ;; Inside the scratch root, which the file tools are allowed to read.
     (should (string-prefix-p (expand-file-name "scratch/" temp-dir) path))
     (with-temp-buffer
       (insert-file-contents path)
       (should (string-match-p "message 1" (buffer-string)))
       (should (string-match-p "\\[user\\]" (buffer-string)))
       (should (string-match-p "\\[assistant\\]" (buffer-string)))))))

(ert-deftest chat-agent-recovery-compacts-dumps-and-summarizes-precisely ()
  "An over-window turn is compacted crudely, dumped, then summarized precisely."
  (chat-test-with-temp-dir
   (let* ((chat-scratch-directory (expand-file-name "scratch/" temp-dir))
          (chat-session-auto-save nil)
          (chat-session-directory temp-dir)
          (session (chat-context-compaction-test--session 12 "overflow"))
          (run (chat-agent--run-create :provider 'kimi-code :model "k3-256k"
                                       :messages (chat-session-messages session)
                                       :session session))
          events retried failed summarizer-messages)
     (cl-letf (((symbol-function 'chat-agent--emit)
                (lambda (_run type &rest arguments)
                  (push (cons type arguments) events)))
               ;; A small limit keeps the fixture a fixture: the recovery is
               ;; what is under test, not the arithmetic of a real window.
               ((symbol-function 'chat-agent--compaction-limit)
                (lambda (_run) 600))
               ((symbol-function 'chat-agent-start)
                (lambda (config)
                  (setq summarizer-messages (plist-get config :messages))
                  ;; A summarizer that read the dump and answered precisely.
                  (funcall (plist-get config :on-event)
                           (list :type 'agent-end :status 'completed
                                 :content "## Goal\nprecise summary"))
                  'fake-run)))
       (should (chat-agent-recover-context-overflow
                run
                (lambda () (setq retried t))
                (lambda (why) (setq failed why)))))
     (should retried)
     (should-not failed)
     ;; The precise summary replaced the crude one over the same range.
     (should (equal "## Goal\nprecise summary"
                    (chat-context-compaction-test--latest-summary session)))
     (should (equal "overflow-precise"
                    (cdr (assoc 'kind (cdr (assoc 'metadata
                                                  (car (last (chat-context-compaction-test--summaries
                                                              session)))))))))
     ;; The summarizer was told where the conversation was dumped.
     (let ((prompt (chat-message-content (cadr summarizer-messages))))
       (should (string-match-p "context-[0-9]*-[0-9]*\\.md" prompt))
       (should (string-match-p "crude-digest" prompt)))
     (let* ((dump (cl-find-if (lambda (entry)
                                (and (eq (car entry) 'compaction)
                                     (plist-get (cdr entry) :dump)))
                              events))
            (path (plist-get (cdr dump) :dump)))
       (should path)
       (should (file-exists-p path)))
     ;; The conversation itself was not rewritten.
     (should (= 12 (length (chat-session-messages session)))))))

(ert-deftest chat-agent-recovery-keeps-the-crude-summary-when-the-model-fails ()
  "A failed precise compaction still leaves the turn recoverable."
  (chat-test-with-temp-dir
   (let* ((chat-scratch-directory (expand-file-name "scratch/" temp-dir))
          (chat-session-auto-save nil)
          (chat-session-directory temp-dir)
          (session (chat-context-compaction-test--session 12 "crude"))
          (run (chat-agent--run-create :provider 'kimi-code :model "k3-256k"
                                       :messages (chat-session-messages session)
                                       :session session))
          retried failed)
     (cl-letf (((symbol-function 'chat-agent--emit) (lambda (&rest _) nil))
               ((symbol-function 'chat-agent--compaction-limit)
                (lambda (_run) 600))
               ((symbol-function 'chat-agent-start)
                (lambda (config)
                  (funcall (plist-get config :on-event)
                           (list :type 'agent-end :status 'error
                                 :reason "summarizer blew up"))
                  'fake-run)))
       (should (chat-agent-recover-context-overflow
                run
                (lambda () (setq retried t))
                (lambda (why) (setq failed why)))))
     (should retried)
     (should-not failed)
     (let ((summary (chat-context-compaction-test--latest-summary session)))
       (should summary)
       ;; The crude summary is the local digest: role-prefixed snippets.
       (should (string-match-p "user: message 1" summary))
       (should (equal "overflow"
                      (cdr (assoc 'kind
                                  (cdr (assoc 'metadata
                                              (car (last (chat-context-compaction-test--summaries
                                                          session)))))))))))))

(ert-deftest chat-agent-recovery-fails-visibly-with-nothing-to-compact ()
  "With no compactable prefix there is nothing to retry, and it says so."
  (chat-test-with-temp-dir
   (let* ((chat-scratch-directory (expand-file-name "scratch/" temp-dir))
          (chat-session-auto-save nil)
          (chat-session-directory temp-dir)
          (session (make-chat-session :id "tiny" :model-id 'kimi-code
                                      :model-name "k3-256k"))
          (run (chat-agent--run-create :provider 'kimi-code :model "k3-256k"
                                       :messages nil :session session))
          retried failed)
     (setf (chat-session-messages session)
           (list (make-chat-message :id "only" :role :user :content "hi")))
     (cl-letf (((symbol-function 'chat-agent--emit) (lambda (&rest _) nil)))
       (should-not (chat-agent-recover-context-overflow
                    run
                    (lambda () (setq retried t))
                    (lambda (why) (setq failed why)))))
     (should-not retried)
     (should failed)
     (should-not (chat-context-compaction-test--summaries session)))))

(ert-deftest chat-agent-recovery-retries-and-reports-when-the-summarizer-cannot-be-reached ()
  "A transport error in the summarizer run is an outcome, not silence.

The precise stage once ignored anything but `agent-end', so a summarizer that
could not be reached left the recovery neither retrying nor failing, and nothing
said why.  A failed precise stage still retries -- the crude digest is already on
the record, which is what makes the turn recoverable -- but it has to be reported.
"
  (chat-test-with-temp-dir
   (let* ((chat-scratch-directory (expand-file-name "scratch/" temp-dir))
          (chat-session-directory temp-dir)
          (chat-session-auto-save nil)
          (session (chat-context-compaction-test--session 8 "unreachable"))
          (run (chat-agent--run-create :provider 'kimi-code :model "k3-256k"
                                       :messages (chat-session-messages session)
                                       :session session))
          events retried)
     (cl-letf (((symbol-function 'chat-agent--emit)
                (lambda (_run type &rest arguments)
                  (push (cons type arguments) events)))
               ((symbol-function 'chat-agent--compaction-limit) (lambda (_run) 600))
               ((symbol-function 'chat-agent-start)
                (lambda (config)
                  (funcall (plist-get config :on-event)
                           (list :type 'error :message "connection reset"))
                  'fake-run)))
       (chat-agent-recover-context-overflow
        run (lambda () (setq retried t)) (lambda (_why) nil)))
     ;; Retried, because the crude digest is in place...
     (should retried)
     ;; ...and reported, because silence was the defect.
     (let ((failure (cl-find-if (lambda (entry)
                                  (and (eq (car entry) 'compaction)
                                       (plist-get (cdr entry) :detail)))
                                events)))
       (should failure)
       (should (string-match-p "could not be reached"
                               (plist-get (cdr failure) :detail))))
     (should (equal "overflow"
                    (cdr (assoc 'kind (cdr (assoc 'metadata
                                                  (car (chat-context-compaction-test--summaries
                                                        session)))))))))))

(ert-deftest chat-agent-recovery-is-attempted-once-per-run ()
  "One recovery per run: a second would re-summarize what was just summarized."
  (let ((run (chat-agent--run-create :provider 'kimi-code :model "k3-256k")))
    (should-not (chat-agent-overflow-recovered-p run))
    (chat-agent--mark-overflow-recovered run)
    (should (chat-agent-overflow-recovered-p run))
    (chat-agent--clear-overflow-recovery run)
    (should-not (chat-agent-overflow-recovered-p run))))

(ert-deftest chat-agent-loop-recovers-an-over-window-turn-once ()
  "An over-window turn is compacted, dumped, re-summarized and retried once.

This is the end-to-end shape of the recovery: the provider refuses the first
request, the session is compacted locally, the model writes a precise summary
after reading the dumped conversation, and the same turn is sent again."
  (chat-test-with-temp-dir
   (let* ((chat-scratch-directory (expand-file-name "scratch/" temp-dir))
          (chat-session-directory temp-dir)
          (chat-session-auto-save nil)
          (chat-agent-overflow-recovery t)
          (chat-context-auto-summary 'deterministic)
          (session (chat-context-compaction-test--session 12 "loop"))
          (calls 0)
          (requests nil)
          (events nil))
     (cl-letf (((symbol-function 'chat-agent--compaction-limit)
                (lambda (_run) 600))
               ((symbol-function 'chat-llm-request-async)
                (lambda (_provider messages success error &optional _options)
                  (cl-incf calls)
                  (push messages requests)
                  (pcase calls
                    ;; First: the provider refuses the request.
                    (1 (funcall error "Prompt is too long: 300000 tokens > 262144 maximum"))
                    ;; Second: the summarizer, reading the dump with its tools.
                    (2 (funcall success (list :content "## Goal\nprecise summary"
                                              :raw-request "r" :raw-response "s")))
                    ;; Third: the retried turn.
                    (_ (funcall success (list :content "最终回答"
                                              :raw-request "r" :raw-response "s"))))
                  'stub-handle))
               ((symbol-function 'chat-llm-cancel-request)
                (lambda (&rest _) t)))
       (chat-agent-start
        (list :provider 'kimi-code
              :model "k3-256k"
              :session session
              :messages (chat-session-messages session)
              :on-event (lambda (event) (push event events))))
       (let ((end (car (last (nreverse events)))))
         (should (eq (plist-get end :type) 'agent-end))
         (should (eq (plist-get end :status) 'completed))
         (should (equal (plist-get end :content) "最终回答")))
       ;; Three requests: the refused one, the summarizer, the retry.
       (should (= calls 3))
       ;; The precise summary is the one left on the session.
       (should (equal "## Goal\nprecise summary"
                      (chat-context-compaction-test--latest-summary session)))
       ;; The summarizer was handed the dump path, not the conversation.
       (let ((summarizer (nth 1 (reverse requests))))
         (should (string-match-p "context-[0-9]*-[0-9]*\\.md"
                                 (format "%s" summarizer))))
       ;; The reader is told it happened: the retry and the compaction that
       ;; made room for it are reported by `chat-agent-recovery-...' tests.
       ))))

(defun chat-context-compaction-test--summary (&optional sections)
  "Return a summary in the contract's shape, over SECTIONS."
  (mapconcat (lambda (section)
               (format "## %s\nSomething decided.\n" section))
             (or sections chat-context-summary-sections)
             "\n"))

;; ------------------------------------------------------------------
;; The summary contract
;; ------------------------------------------------------------------

(ert-deftest chat-context-summary-contract-bounds-and-keeps-what-is-usable ()
  "A summary is bounded because it enters a request, and never silently empty.

Coverage is reported rather than enforced: the section list is what the prompt
asks for, not a schema the answer is measured against, so a summary that
answers in fewer sections is still the model's reading of the conversation and
is kept.  What must not happen is a summary longer than its bound entering the
next request, or an empty one standing in for the conversation."
  (let ((summary (chat-context-compaction-test--summary)))
    ;; Trimmed, and otherwise left exactly as the model wrote it.
    (should (equal (string-trim summary)
                   (chat-context-normalize-summary summary)))
    (should-not (chat-context-summary-missing-sections summary)))
  ;; A section the prompt asked for and the model did not answer with is
  ;; reported, and the summary is kept anyway.
  (let ((partial (chat-context-compaction-test--summary
                  (butlast chat-context-summary-sections))))
    (should (equal (string-trim partial)
                   (chat-context-normalize-summary partial)))
    (should (equal (list (car (last chat-context-summary-sections)))
                   (chat-context-summary-missing-sections partial))))
  ;; Nothing at all is not a summary: the caller keeps the digest instead.
  (should-not (chat-context-normalize-summary nil))
  (should-not (chat-context-normalize-summary "   \n" )))

(ert-deftest chat-context-summary-contract-truncates-a-long-one ()
  "A summary longer than the bound is truncated, not refused."
  (let* ((long (replace-regexp-in-string
                "Something decided."
                (make-string 4000 ?x)
                (chat-context-compaction-test--summary)))
         (bounded (chat-context-normalize-summary long)))
    (should bounded)
    (should (<= (length bounded) chat-context-summary-max-chars))
    (should (string-match-p "(summary truncated)" bounded))))

;; ------------------------------------------------------------------
;; What a summarizer is allowed to read
;; ------------------------------------------------------------------

(ert-deftest chat-agent-summarizer-is-rooted-at-the-dump-it-reads ()
  "The summarizer's route covers the dump, because that is all it needs.

A routed tool call replaces the file allow-list with the route's own effect
root, so a summarizer that inherited the user's project root had every read of
its own dump refused -- the precise stage could not read what it had just been
told to read."
  (chat-test-with-temp-dir
   (let* ((chat-scratch-directory (expand-file-name "scratch/" temp-dir))
          (chat-session-directory temp-dir)
          (chat-session-auto-save nil)
          (project (expand-file-name "project/" temp-dir))
          (session (chat-context-compaction-test--session 4 "rooted")))
     (make-directory project t)
     (chat-session-set-root-directory session project)
     (chat-session-set-working-directory session project)
     (let* ((dump (chat-context-dump-messages
                   session (chat-session-messages session)))
            (dump-directory (file-name-as-directory
                             (file-truename (file-name-directory dump))))
            (summarizer (chat-agent--read-only-session
                         session (file-name-directory (file-truename dump))))
            (chat-tool-caller-current-session summarizer)
            (chat-tool-caller-current-route nil))
       (chat-work-target-ensure-active summarizer)
       (should (equal dump-directory
                      (file-name-as-directory
                       (chat-work-target-active-root summarizer))))
       (should-not (equal (file-name-as-directory (file-truename project))
                          (file-name-as-directory
                           (chat-work-target-active-root summarizer))))
       ;; The read tool, under that one root, reads the dump and reports both
       ;; the text and the whole file's own size.
       (let ((chat-files-allowed-directories (list dump-directory)))
         (let ((result (chat-files-read dump)))
           (should (string-match-p "message 1" (plist-get result :content)))
           (should (= (plist-get result :file-lines)
                      (plist-get result :lines)))))))))

(ert-deftest chat-agent-summarizer-cannot-read-the-project-it-describes ()
  "Narrowing the summarizer to the dump keeps the user's tree out of reach."
  (chat-test-with-temp-dir
   (let* ((chat-scratch-directory (expand-file-name "scratch/" temp-dir))
          (chat-session-directory temp-dir)
          (chat-session-auto-save nil)
          (project (expand-file-name "project/" temp-dir))
          (session (chat-context-compaction-test--session 4 "closed")))
     (make-directory project t)
     (with-temp-file (expand-file-name "secret.txt" project)
       (insert "do not summarize me"))
     (chat-session-set-root-directory session project)
     (chat-session-set-working-directory session project)
     (let* ((dump (chat-context-dump-messages
                   session (chat-session-messages session)))
            (dump-directory (file-name-as-directory
                             (file-truename (file-name-directory dump))))
            (summarizer (chat-agent--read-only-session
                         session (file-name-directory (file-truename dump))))
            (chat-tool-caller-current-session summarizer)
            (chat-tool-caller-current-route nil))
       (chat-work-target-ensure-active summarizer)
       (let ((chat-files-allowed-directories
              (list (file-name-as-directory
                     (chat-work-target-active-root summarizer)))))
         (should-error (chat-files-read (expand-file-name "secret.txt" project))
                       :type 'error))))))

(ert-deftest chat-context-the-summarizer-prompt-asks-for-every-section ()
  "The prompt has to say that an omitted heading is a failure.

Measured on a live provider: two summaries in a row answered one or two of the
six requested sections and left the rest out, which is the difference between a
summary that can replace a conversation and one that cannot.  The instruction now
says so, and names the file the conversation is in.
"
  (let ((prompt (chat-context--summarization-system-prompt)))
    (dolist (section chat-context-summary-sections)
      (should (string-match-p (regexp-quote (format "## %s" section)) prompt)))
    (should (string-match-p "failed summary" prompt))
    (should (string-match-p "read what you need" prompt))))

(provide 'test-chat-context-compaction)
;;; test-chat-context-compaction.el ends here
