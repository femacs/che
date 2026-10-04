;;; test-che-context-compaction.el --- Compaction and overflow recovery -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; Author: che contributors
;; Keywords: tests

;;; Commentary:

;; Two mechanisms share this file because they are two halves of one contract:
;; a compaction that runs while there is still room, and a recovery that runs
;; after the provider has already refused the request for being too large.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-context)
(require 'che-agent-compaction)
(require 'che-files)
(require 'che-tool-caller)
(require 'che-work-target)

(defvar che-context-compaction-test--serial 0
  "Counter keeping each test session's id its own.

An automatic compaction is refused while another is in flight for the same
session, so two tests sharing an id would share that guard and one of them
would see nothing happen."
  )

(defun che-context-compaction-test--session (count &optional prefix)
  "Return a session of COUNT messages, sized to be compactable."
  (let ((session (make-che-session
                  :id (format "%s-session-%d" (or prefix "compact")
                              (cl-incf che-context-compaction-test--serial))
                  :created-at (current-time) :updated-at (current-time)
                  :model-id 'kimi-code
                  :model-name "k3-256k")))
    (setf (che-session-messages session)
          (cl-loop for index from 1 to count
                   collect
                   (make-che-message
                    :id (format "%s-%d" (or prefix "m") index)
                    :role (if (cl-oddp index) :user :assistant)
                    :content (format "message %d %s" index
                                     (make-string 400 (+ ?a (% index 26)))))))
    session))

(defun che-context-compaction-test--summaries (session)
  "Return SESSION's durable summary records."
  (che-session-summaries session))

(defun che-context-compaction-test--latest-summary (session)
  "Return the text of SESSION's latest durable summary."
  (let ((entry (car (last (che-context-compaction-test--summaries session)))))
    (and entry (cdr (assoc 'summary entry)))))

(ert-deftest che-context-compaction-selects-declared-stream-mode ()
  "Request preferences use the session model and defer exact fixed options."
  (dolist (case '((t unknown (:stream t))
                  (nil unknown (:stream nil))
                  (unknown unknown (:stream nil))
                  (t (:stream nil) nil)
                  (t (:stream t) nil)))
    (let* ((che-session-auto-save nil)
           (session (che-context-compaction-test--session 8))
           (resolve (symbol-function 'che-model-capabilities-resolve))
           options)
      (cl-letf (((symbol-function 'che-model-capabilities-resolve)
                 (lambda (provider &optional model)
                   (should (equal model "k3-256k"))
                   (let ((facts (funcall resolve provider model)))
                     (setf (che-model-capabilities-stream facts) (nth 0 case)
                           (che-model-capabilities-fixed-options facts) (nth 1 case))
                     facts)))
                ((symbol-function 'che-model-request-events)
                 (lambda (_provider _messages _callback &optional request-options)
                   (setq options request-options)
                   'cancellable-handle)))
        (should (eq 'cancellable-handle
                    (che-context-compact-session-with-llm
                     session #'ignore #'ert-fail 2000))))
      (should (equal "k3-256k" (plist-get options :model)))
      (should (eq session (plist-get options :connection-session)))
      (if (nth 2 case)
          (progn
            (should (plist-member options :stream))
            (should (equal (plist-get options :stream)
                           (plist-get (nth 2 case) :stream))))
        (should-not (plist-member options :stream)))
      (should-not (che-session-summaries session)))))

(ert-deftest che-context-compaction-declares-receipt-purpose ()
  "Summary requests are classified without adding a request or context."
  (let* ((che-session-auto-save nil)
         (session (che-context-compaction-test--session 8))
         (calls 0) identity)
    (cl-letf (((symbol-function 'che-model-request-events)
               (lambda (_provider messages _listener &optional options)
                 (cl-incf calls)
                 (should (= 2 (length messages)))
                 (should (eq session (plist-get options :connection-session)))
                 (setq identity
                       (che-llm--request-identity
                        (append options (list :session-id (che-session-id session)))))
                 'summary-handle)))
      (should (eq 'summary-handle
                  (che-context-compact-session-with-llm
                   session #'ignore #'ert-fail 2000))))
    (should (= 1 calls))
    (should (equal "context-compaction" (plist-get identity :purpose)))
    (should (equal (che-session-id session) (plist-get identity :session-id)))
    (should-not (che-session-summaries session))))

(ert-deftest che-context-compaction-stream-persists-only-completed-content ()
  "Intermediate model events never become a durable summary."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save nil)
         (session (che-context-compaction-test--session 8))
         callback stored)
    (cl-letf (((symbol-function 'che-model-request-events)
               (lambda (_provider _messages listener &optional _options)
                 (setq callback listener)
                 'handle)))
      (che-context-compact-session-with-llm
       session (lambda (entry) (setq stored entry)) #'ert-fail 2000))
    (funcall callback
             (che-model-event-create :type 'text-delta
                                     :payload '(:delta "partial")))
    (should-not stored)
    (should-not (che-session-summaries session))
    (funcall callback
             (che-model-event-create
              :type 'completed :payload '(:result (:content "Complete summary"))))
    (che-test-store-wait (lambda () stored))
    (should (equal "Complete summary" (cdr (assoc 'summary stored)))))))

(ert-deftest che-context-compaction-stream-resolves-configured-default-model ()
  "An unnamed session uses the same configured model as the request runtime."
  (let ((session (make-che-session :model-id 'summary-fixture)))
    (cl-letf (((symbol-function 'che-llm--ensure-provider)
               (lambda (provider)
                 (should (eq provider 'summary-fixture))
                 '(:model "configured-model")))
              ((symbol-function 'che-model-capabilities-resolve)
               (lambda (provider model)
                 (should (eq provider 'summary-fixture))
                 (should (equal model "configured-model"))
                 (che-model-capabilities-create :stream t))))
      (should (equal '(:stream t)
                     (che-context--summarization-stream-options session))))))

;; ------------------------------------------------------------------
;; What a summarizer is given
;; ------------------------------------------------------------------

(ert-deftest che-context-summarization-source-prefers-the-real-messages ()
  "A summarizer that can be sent the real text is sent the real text.

That is the whole difference between a summary that keeps a file path and one
that keeps the shape of a file path."
  (let* ((messages (list (make-che-message :id "u-1" :role :user
                                            :content "keep exact path src/app.el:42")
                         (make-che-message :id "a-1" :role :assistant
                                            :content "noted")))
         (input (che-context--summarization-source messages 200000)))
    (should (eq (cdr input) 'messages))
    (should (string-match-p "src/app\\.el:42" (car input)))
    (should (string-match-p "\\[user\\]" (car input)))))

(ert-deftest che-context-summarization-budget-matches-whole-text-boundaries ()
  "Budgeting includes separators and rounds ASCII only once across messages."
  (let ((che-context-summarization-input-max-ratio 1))
    (dolist (contents '(("a" "b" "c") ("ab" "cd") ("中" "aſbKcİd") nil))
      (let* ((messages (mapcar (lambda (content)
                                (make-che-message :role :user :content content))
                              contents))
             (text (string-join (mapcar #'che-context--summary-message-text messages)
                                "\n\n"))
             (cost (che-context-count-tokens text))
             (digest (che-context--durable-summary-text nil messages)))
        (dolist (limit (delete-dups (list 1 (max 1 (1- cost)) (max 1 cost) (1+ cost))))
          (should (equal (if (<= cost limit) (cons text 'messages)
                           (cons digest 'digest))
                         (che-context--summarization-source messages limit))))))))

(ert-deftest che-context-summarization-stops-formatting-after-budget-is-exceeded ()
  "An already oversized prefix does not format the messages it will discard."
  (let* ((messages (cl-loop repeat 40 collect
                           (make-che-message :role :user :content (make-string 2000 ?中))))
         (formatter (symbol-function 'che-context--summary-message-text))
         (digest (che-context--durable-summary-text nil messages))
         (formatted 0) input)
    (cl-letf (((symbol-function 'che-context--summary-message-text)
               (lambda (message)
                 (cl-incf formatted)
                 (funcall formatter message))))
      (setq input (che-context--summarization-source messages 1000)))
    (should (= 1 formatted))
    (should (equal (cons digest 'digest) input))))

(ert-deftest che-context-summarization-source-degrades-when-it-cannot-fit ()
  "A segment larger than the summarization share falls back to its digest.

The summarization request shares the window with every other request, so an
input that would overflow it is exactly the case this bound exists for."
  (let* ((messages (cl-loop for index from 1 to 40
                            collect (make-che-message
                                     :id (format "big-%d" index) :role :user
                                     :content (concat "UNIQUE-MARKER "
                                                      (make-string 2000 ?x)))))
         (input (che-context--summarization-source messages 1000)))
    (should (eq (cdr input) 'digest))
    ;; The digest is one snippet per message, so it fits where the real text
    ;; does not, and it still names what happened.
    (should (< (length (car input)) 5000))
    (should (string-match-p "user:" (car input)))
    (should-not (string-match-p (make-string 2000 ?x) (car input)))))

(ert-deftest che-context-summarization-request-keeps-the-system-prompt-and-history ()
  "Compaction adds a summary; it does not rewrite the conversation.

The base system prompt and every recorded message are the session's, and a
compaction that edited them would make the transcript disagree with what the
model was told."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save nil)
         (session (che-context-compaction-test--session 8))
         (before (copy-tree (che-session-messages session)))
         (stored nil)
         (request nil)
         (request-options nil)
         (stub (lambda (_provider messages callback &optional options)
                 (setq request messages
                       request-options options)
                 (funcall callback
                          (che-model-event-create
                           :type 'completed
                           :payload (list :result
                                          (list :content "## Goal\nship it"))))
                 'handle)))
    (cl-letf (((symbol-function 'che-model-request-events) stub))
      (che-context-compact-session-with-llm session (lambda (entry) (setq stored entry)) #'ert-fail 2000)
      (che-test-store-wait (lambda () stored)))
    ;; The request carries the fixed system instruction and the real text.
    (should (eq :system (che-message-role (car request))))
    (dolist (section che-context-summary-sections)
      (should (string-match-p (regexp-quote (format "## %s" section))
                              (che-message-content (car request)))))
    (should (string-match-p "message 1" (che-message-content (cadr request))))
    (should (eq (plist-get request-options :connection-session) session))
    ;; Nothing in the conversation itself moved.
    (should (equal before (che-session-messages session)))
    (should (equal "## Goal\nship it"
                   (che-context-compaction-test--latest-summary session))))))

(ert-deftest che-context-summarization-request-carries-the-previous-summary ()
  "A second compaction updates the previous summary instead of re-digesting it."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save nil)
         (session (che-context-compaction-test--session 6))
         (stored nil)
         (requests nil))
    (cl-flet ((answer ()
                (lambda (_provider messages callback &optional _options)
                  (push messages requests)
                  (funcall callback
                           (che-model-event-create
                            :type 'completed
                            :payload (list :result (list :content "Summary one"))))
                  'handle)))
      (cl-letf (((symbol-function 'che-model-request-events) (answer)))
        (che-context-compact-session-with-llm session (lambda (entry) (setq stored entry)) #'ert-fail 900)
        (che-test-store-wait (lambda () stored))
        (let ((append-handle
               (che-session-append-messages-async
                session (cl-loop for index from 9 to 14
                                 collect (make-che-message
                                          :id (format "m-%d" index) :role :user
                                          :content (format "later message %d %s" index (make-string 400 ?z)))))))
          (che-test-store-wait (lambda () (che-session-store-handle-done-p append-handle)))
          (should (che-session-store-handle-committed-p append-handle)))
        (setq stored nil)
        (che-context-compact-session-with-llm session (lambda (entry) (setq stored entry)) #'ert-fail 900)
        (che-test-store-wait (lambda () stored))))
    (should (= (length requests) 2))
    (let ((second (che-message-content (cadr (car requests)))))
      (should (string-match-p "<previous-summary>" second))
      (should (string-match-p "Summary one" second))))))

;; ------------------------------------------------------------------
;; Automatic compaction at the threshold
;; ------------------------------------------------------------------

(ert-deftest che-context-auto-compaction-summarizes-with-the-model ()
  "Crossing the ratio starts one model compaction and records the outcome."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save nil)
          (che-context-auto-summary 'model)
          (session (che-context-compaction-test--session 6))
          events)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider _messages callback &optional _options)
                  (funcall callback
                           (che-model-event-create
                            :type 'completed
                            :payload (list :result (list :content "Auto summary"))))
                  'handle))
               ((symbol-function 'che-event-emit)
                (lambda (type &rest arguments)
                  (push (cons type arguments) events))))
       (che-context-maybe-auto-compact session 900 (list :should-compact t))
       (che-test-store-wait (lambda () (not (che-context-auto-compaction-running-p session))))
       (should (equal "Auto summary"
                      (che-context-compaction-test--latest-summary session)))
       (should-not (che-context-auto-compaction-running-p session))
       (should (eq 'compaction (car (car events))))))))

(ert-deftest che-context-auto-compaction-does-nothing-below-the-threshold ()
  "A session with room is left alone; nothing is spent on it."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-context-compaction-test--session 6))
          called)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (&rest _) (setq called t) 'handle)))
       (che-context-maybe-auto-compact session 900 (list :should-compact nil))
       (should-not called)
       (should-not (che-context-compaction-test--summaries session))))))

(ert-deftest che-context-auto-compaction-runs-one-at-a-time ()
  "A second request while one is in flight is refused, not queued."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save nil)
          (session (che-context-compaction-test--session 6))
          starts)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (&rest _) (push 'started starts) 'handle)))
       (che-context-maybe-auto-compact session 900 (list :should-compact t))
       (che-context-maybe-auto-compact session 900 (list :should-compact t))
       (should (= (length starts) 1))
       (should (che-context-auto-compaction-running-p session))))))

(ert-deftest che-context-auto-compaction-failure-leaves-the-turn-alone ()
  "A model compaction that fails reports; it does not raise or wedge."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save nil)
          (session (che-context-compaction-test--session 6))
          events)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider _messages callback &optional _options)
                  (funcall callback
                           (che-model-event-create
                            :type 'error
                            :payload (list :message "provider is down")))
                  'handle))
               ((symbol-function 'che-event-emit)
                (lambda (type &rest arguments) (push (cons type arguments) events))))
       (che-context-maybe-auto-compact session 900 (list :should-compact t))
       ;; The attempt is over, the marker is clear, and the request builder's
       ;; deterministic digest is still what protects the next turn.
       (should-not (che-context-auto-compaction-running-p session))
       (should (eq 'compaction (car (car events))))))))

;; ------------------------------------------------------------------
;; Overflow: detection, dump, recovery
;; ------------------------------------------------------------------

(ert-deftest che-context-overflow-error-is-recognized ()
  "The provider errors that mean too large are recognized, others are not."
  (dolist (message '("Prompt is too long: 269432 tokens > 262144 maximum"
                     "This model's maximum context length is 128000 tokens"
                     "input length and `max_tokens` exceed context limit"
                     "Request exceeds the context window, reduce the length"))
    (should (che-context-overflow-error-p message)))
  (dolist (message '("Provider stream error"
                     "connect timed out"
                     "Permission denied for that path"
                     "Tool error: file not found"))
    (should-not (che-context-overflow-error-p message))
    (should-not (che-context-overflow-error-p nil))))

(ert-deftest che-context-dump-writes-the-dropped-conversation ()
  "The dump holds the conversation, labelled by role, where tools can read it."
  (che-test-with-temp-dir
   (let* ((che-scratch-directory (expand-file-name "scratch/" temp-dir))
          (session (che-context-compaction-test--session 4 "dump"))
          (messages (cl-subseq (che-session-messages session) 0 2))
          (path (che-context-dump-messages session messages)))
     (should (file-exists-p path))
     ;; Inside the scratch root, which the file tools are allowed to read.
     (should (string-prefix-p (expand-file-name "scratch/" temp-dir) path))
     (with-temp-buffer
       (insert-file-contents path)
       (should (string-match-p "message 1" (buffer-string)))
       (should (string-match-p "\\[user\\]" (buffer-string)))
       (should (string-match-p "\\[assistant\\]" (buffer-string)))))))

(ert-deftest che-agent-recovery-compacts-dumps-and-summarizes-precisely ()
  "An over-window turn is compacted crudely, dumped, then summarized precisely."
  (che-test-with-temp-dir
   (let* ((che-scratch-directory (expand-file-name "scratch/" temp-dir))
          (che-session-auto-save nil)
          (che-session-directory temp-dir)
          (session (che-context-compaction-test--session 12 "overflow"))
          (run (che-agent--run-create :provider 'kimi-code :model "k3-256k"
                                       :messages (che-session-messages session)
                                       :session session))
          events retried failed summarizer-messages)
     (cl-letf (((symbol-function 'che-agent--emit)
                (lambda (_run type &rest arguments)
                  (push (cons type arguments) events)))
               ;; A small limit keeps the fixture a fixture: the recovery is
               ;; what is under test, not the arithmetic of a real window.
               ((symbol-function 'che-agent--compaction-limit)
                (lambda (_run) 600))
               ((symbol-function 'che-agent-start)
                (lambda (config)
                  (setq summarizer-messages (plist-get config :messages))
                  ;; A summarizer that read the dump and answered precisely.
                  (funcall (plist-get config :on-event)
                           (list :type 'agent-end :status 'completed
                                 :content "## Goal\nprecise summary"))
                  'fake-run)))
       (should (che-agent-recover-context-overflow
                run
                (lambda () (setq retried t))
                (lambda (why) (setq failed why))))
       (che-test-store-wait (lambda () (or retried failed))))
     (should retried)
     (should-not failed)
     ;; The precise summary replaced the crude one over the same range.
     (should (equal "## Goal\nprecise summary"
                    (che-context-compaction-test--latest-summary session)))
     (should (equal "overflow-precise"
                    (cdr (assoc 'kind (cdr (assoc 'metadata
                                                  (car (last (che-context-compaction-test--summaries
                                                              session)))))))))
     ;; The summarizer was told where the conversation was dumped.
     (let ((prompt (che-message-content (cadr summarizer-messages))))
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
     (should (= 12 (length (che-session-messages session)))))))

(ert-deftest che-agent-recovery-keeps-the-crude-summary-when-the-model-fails ()
  "A failed precise compaction still leaves the turn recoverable."
  (che-test-with-temp-dir
   (let* ((che-scratch-directory (expand-file-name "scratch/" temp-dir))
          (che-session-auto-save nil)
          (che-session-directory temp-dir)
          (session (che-context-compaction-test--session 12 "crude"))
          (run (che-agent--run-create :provider 'kimi-code :model "k3-256k"
                                       :messages (che-session-messages session)
                                       :session session))
          retried failed)
     (cl-letf (((symbol-function 'che-agent--emit) (lambda (&rest _) nil))
               ((symbol-function 'che-agent--compaction-limit)
                (lambda (_run) 600))
               ((symbol-function 'che-agent-start)
                (lambda (config)
                  (funcall (plist-get config :on-event)
                           (list :type 'agent-end :status 'error
                                 :reason "summarizer blew up"))
                  'fake-run)))
       (should (che-agent-recover-context-overflow
                run
                (lambda () (setq retried t))
                (lambda (why) (setq failed why))))
       (che-test-store-wait (lambda () (or retried failed))))
     (should retried)
     (should-not failed)
     (let ((summary (che-context-compaction-test--latest-summary session)))
       (should summary)
       ;; The crude summary is the local digest: role-prefixed snippets.
       (should (string-match-p "user: message 1" summary))
       (should (equal "overflow"
                      (cdr (assoc 'kind
                                  (cdr (assoc 'metadata
                                              (car (last (che-context-compaction-test--summaries
                                                          session)))))))))))))

(ert-deftest che-agent-recovery-fails-visibly-with-nothing-to-compact ()
  "With no compactable prefix there is nothing to retry, and it says so."
  (che-test-with-temp-dir
   (let* ((che-scratch-directory (expand-file-name "scratch/" temp-dir))
          (che-session-auto-save nil)
          (che-session-directory temp-dir)
          (session (make-che-session :id "tiny" :model-id 'kimi-code
                                      :model-name "k3-256k"))
          (run (che-agent--run-create :provider 'kimi-code :model "k3-256k"
                                       :messages nil :session session))
          retried failed)
     (setf (che-session-messages session)
           (list (make-che-message :id "only" :role :user :content "hi")))
     (cl-letf (((symbol-function 'che-agent--emit) (lambda (&rest _) nil)))
       (should-not (che-agent-recover-context-overflow
                    run
                    (lambda () (setq retried t))
                    (lambda (why) (setq failed why)))))
     (should-not retried)
     (should failed)
     (should-not (che-context-compaction-test--summaries session)))))

(ert-deftest che-agent-recovery-retries-and-reports-when-the-summarizer-cannot-be-reached ()
  "A transport error in the summarizer run is an outcome, not silence.

The precise stage once ignored anything but `agent-end', so a summarizer that
could not be reached left the recovery neither retrying nor failing, and nothing
said why.  A failed precise stage still retries -- the crude digest is already on
the record, which is what makes the turn recoverable -- but it has to be reported.
"
  (che-test-with-temp-dir
   (let* ((che-scratch-directory (expand-file-name "scratch/" temp-dir))
          (che-session-directory temp-dir)
          (che-session-auto-save nil)
          (session (che-context-compaction-test--session 8 "unreachable"))
          (run (che-agent--run-create :provider 'kimi-code :model "k3-256k"
                                       :messages (che-session-messages session)
                                       :session session))
          events retried)
     (cl-letf (((symbol-function 'che-agent--emit)
                (lambda (_run type &rest arguments)
                  (push (cons type arguments) events)))
               ((symbol-function 'che-agent--compaction-limit) (lambda (_run) 600))
               ((symbol-function 'che-agent-start)
                (lambda (config)
                  (funcall (plist-get config :on-event)
                           (list :type 'error :message "connection reset"))
                  'fake-run)))
       (che-agent-recover-context-overflow
        run (lambda () (setq retried t)) (lambda (_why) nil))
       (che-test-store-wait (lambda () retried)))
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
                                                  (car (che-context-compaction-test--summaries
                                                        session)))))))))))

(ert-deftest che-agent-recovery-is-attempted-once-per-run ()
  "One recovery per run: a second would re-summarize what was just summarized."
  (let ((run (che-agent--run-create :provider 'kimi-code :model "k3-256k")))
    (should-not (che-agent-overflow-recovered-p run))
    (che-agent--mark-overflow-recovered run)
    (should (che-agent-overflow-recovered-p run))
    (che-agent--clear-overflow-recovery run)
    (should-not (che-agent-overflow-recovered-p run))))

(ert-deftest che-agent-loop-recovers-an-over-window-turn-once ()
  "An over-window turn is compacted, dumped, re-summarized and retried once.

This is the end-to-end shape of the recovery: the provider refuses the first
request, the session is compacted locally, the model writes a precise summary
after reading the dumped conversation, and the same turn is sent again."
  (che-test-with-temp-dir
   (let* ((che-scratch-directory (expand-file-name "scratch/" temp-dir))
          (che-session-directory temp-dir)
          (che-session-auto-save nil)
          (che-agent-overflow-recovery t)
          (che-context-auto-summary 'deterministic)
          (session (che-context-compaction-test--session 12 "loop"))
          (calls 0)
          (requests nil)
          (events nil) run)
     (cl-letf (((symbol-function 'che-agent--compaction-limit)
                (lambda (_run) 600))
               ((symbol-function 'che-llm-request-async)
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
               ((symbol-function 'che-llm-cancel-request)
                (lambda (&rest _) t)))
       (setq run (che-agent-start
        (list :provider 'kimi-code
              :model "k3-256k"
              :session session
              :messages (che-session-messages session)
              :on-event (lambda (event) (push event events)))))
       (che-test-store-wait (lambda () (che-agent-run-state-done run)))
       (let ((end (car (last (nreverse events)))))
         (should (eq (plist-get end :type) 'agent-end))
         (should (eq (plist-get end :status) 'completed))
         (should (equal (plist-get end :content) "最终回答")))
       ;; Three requests: the refused one, the summarizer, the retry.
       (should (= calls 3))
       ;; The precise summary is the one left on the session.
       (should (equal "## Goal\nprecise summary"
                      (che-context-compaction-test--latest-summary session)))
       ;; The summarizer was handed the dump path, not the conversation.
       (let ((summarizer (nth 1 (reverse requests))))
         (should (string-match-p "context-[0-9]*-[0-9]*\\.md"
                                 (format "%s" summarizer))))
       ;; The reader is told it happened: the retry and the compaction that
       ;; made room for it are reported by `che-agent-recovery-...' tests.
       ))))

(defun che-context-compaction-test--observer-control (operation &optional fallback)
  "Keep OPERATION authoritative after summary ACK, including FALLBACK."
  (che-test-with-temp-dir
   (let* ((che-scratch-directory (expand-file-name "scratch/" temp-dir))
          (che-session-directory temp-dir)
          (che-agent-overflow-recovery t)
          (che-context-auto-summary 'deterministic)
          (session (che-context-compaction-test--session 12 "observer"))
          (calls 0) (controls 0) run)
     (cl-letf (((symbol-function 'che-agent--compaction-limit) (lambda (_run) 600))
               ((symbol-function 'che-llm-request-async)
                (lambda (_provider _messages success error &optional _options)
                  (cl-incf calls)
                  (pcase calls
                    (1 (funcall error "Prompt is too long: 300000 tokens > 262144 maximum"))
                    (2 (if fallback (funcall error "summary transport unavailable")
                         (funcall success '(:content "## Goal\nprecise summary"))))
                    (_ (funcall success '(:content "final answer"))))
                  'observer-request))
               ((symbol-function 'che-llm-cancel-request) (lambda (&rest _) t)))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (che-session-messages session)
                    :on-event
                    (lambda (event)
                      (when (and (eq 'compaction (plist-get event :type))
                                 (equal (plist-get event :repair)
                                        (if fallback "deterministic-digest" "model-summary"))
                                 (or (not fallback) (plist-get event :detail))
                                 (= 0 controls))
                        (cl-incf controls)
                        (pcase operation
                          ('pause (che-agent-pause run "summary-pause"))
                          ('hold (che-agent-hold run "summary-hold"))
                          ('cancel (che-agent-cancel run))))))))
       (if (eq operation 'cancel)
           (progn
             (che-test-store-wait (lambda () (che-agent-run-state-done run)))
             (should (eq 'cancelled (che-agent-run-state-status run)))
             (should (= 2 calls)))
         (let ((expected (if (eq operation 'pause) 'paused 'held)))
           (che-test-store-wait
            (lambda ()
              (let ((record (che-run-intervention-current session (che-agent-run-state-run-id run))))
                (and record (eq expected (che-run-intervention-state record))))))
           (should (= 2 calls))
           (should (functionp (che-agent-run-state-intervention-continuation run)))
           (should (che-agent-resume run "summary-resume"))
           (che-test-store-wait (lambda () (che-agent-run-state-done run)))
           (should (= 3 calls))
           (should (eq 'completed (che-agent-run-state-status run)))))
       (should (= 1 controls))
       (should (equal (if fallback "overflow" "overflow-precise")
                      (alist-get 'kind (alist-get 'metadata (car (last (che-session-summaries session)))))))))))

(ert-deftest che-agent-overflow-summary-observer-pause-blocks-retry ()
  (che-context-compaction-test--observer-control 'pause))
(ert-deftest che-agent-overflow-summary-observer-hold-blocks-retry ()
  (che-context-compaction-test--observer-control 'hold))
(ert-deftest che-agent-overflow-summary-observer-cancel-blocks-retry ()
  (che-context-compaction-test--observer-control 'cancel))
(ert-deftest che-agent-overflow-fallback-observer-pause-blocks-retry ()
  (che-context-compaction-test--observer-control 'pause t))
(ert-deftest che-agent-overflow-fallback-observer-hold-blocks-retry ()
  (che-context-compaction-test--observer-control 'hold t))
(ert-deftest che-agent-overflow-fallback-observer-cancel-blocks-retry ()
  (che-context-compaction-test--observer-control 'cancel t))

(ert-deftest che-session-summary-chain-waits-for-ack-and-keeps-identities ()
  "Delayed summary and metadata updates publish once in owned order."
  (che-test-with-temp-dir
   (let* ((che-session-writer--worker-file
           (che-test-writer-wrapper
            temp-dir '(advice-add 'che-session-writer-worker--atomic :before
                                 (lambda (_file _bytes) (sleep-for 0.25)))))
          (session (che-session-create "summary chain" 'kimi-code))
          (text (copy-sequence "sealed summary"))
          (metadata (list (cons 'throughMessageId "anchor") (cons 'identityRuntimeId "first")))
          (ticks 0) notifications timer)
     (unwind-protect
         (let* ((summary (che-session-add-summary session text metadata
                          (lambda (entry) (push (cons 'summary entry) notifications))))
                (head (plist-get (che-session-store-candidate-sealed
                                 (che-session--owned-predecessor (che-session-storage session))) :session))
                (id (alist-get 'id (car (che-session-summaries head))))
                (updated (che-session-update-summary-metadata session id
                          '((identityRuntimeId . "second"))
                          (lambda (entry) (push (cons 'updated entry) notifications)))))
           (setq timer (run-at-time 0.005 0.005 (lambda () (cl-incf ticks))))
           (aset text 0 ?X)
           (setcdr (car metadata) "tampered")
           (should-not (che-session-summaries session))
           (should-not notifications)
           (should-not (che-session-update-summary-metadata session id
                        '((identityRuntimeId . "second")) (lambda (_entry) (ert-fail "Duplicate callback"))))
           (che-test-store-wait (lambda () (che-session-store-handle-done-p updated)))
           (dolist (handle (list summary updated))
             (should (che-session-store-handle-committed-p handle))
             (should-not (che-session-store-handle-reason handle)))
           (should (> ticks 10))
           (should (equal '(summary updated) (mapcar #'car (reverse notifications))))
           (should (= 1 (length (che-session-summaries session))))
           (let ((entry (car (che-session-summaries session))))
             (should (equal "sealed summary" (alist-get 'summary entry)))
             (should (equal "anchor" (alist-get 'throughMessageId (alist-get 'metadata entry))))
             (should (equal "second" (alist-get 'identityRuntimeId (alist-get 'metadata entry)))))
           (should-not (che-session-update-summary-metadata session id '((identityRuntimeId . "second"))))
           (should (= 2 (length notifications))))
       (when timer (cancel-timer timer))))))

(ert-deftest che-session-summary-write-failure-publishes-no-record ()
  "Native write failure leaves summary authority and callback closed."
  (che-test-with-temp-dir
   (let* ((che-session-writer--worker-file
           (che-test-writer-wrapper
            temp-dir '(advice-add 'che-session-writer-worker--atomic :before
                                 (lambda (_file _bytes) (error "Injected summary write failure")))))
          (session (che-session-create "summary failure" 'kimi-code))
          called
          (handle (che-session-add-summary session "failed" nil (lambda (_entry) (setq called t)))))
     (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
     (should-not (che-session-store-handle-committed-p handle))
     (should-not called)
     (should-not (che-session-summaries session))
     (should-not (che-session-committed-view session))
     (should (che-session-store-frozen-p
              (che-session-store-get che-session-directory (che-session-id session)))))))

(ert-deftest che-agent-overflow-summary-write-failure-blocks-summarizer-and-retry ()
  "A failed digest commit never reaches the summarizer or retry transport."
  (che-test-with-temp-dir
   (let* ((che-scratch-directory (expand-file-name "scratch/" temp-dir))
          (che-session-writer--worker-file
           (che-test-writer-wrapper
            temp-dir '(advice-add 'write-region :before
                                 (lambda (start _end file &rest _args)
                                   (when (and (stringp file) (string-suffix-p ".jsonl" file)
                                              (string-match-p "\"summaries\":\\[{"
                                                              (if (stringp start) start (buffer-string))))
                                     (error "Injected digest write failure"))))))
          (session (che-context-compaction-test--session 12 "write-failure"))
          (calls 0) run)
     (cl-letf (((symbol-function 'che-agent--compaction-limit) (lambda (_run) 600))
               ((symbol-function 'che-llm-request-async)
                (lambda (_provider _messages _success error &optional _options)
                  (cl-incf calls)
                  (funcall error "Prompt is too long: 300000 tokens > 262144 maximum")
                  'write-failure-request)))
       (setq run (che-agent-start
                  (list :provider 'kimi-code :model "k3-256k" :session session
                        :messages (che-session-messages session))))
       (che-test-store-wait (lambda () (che-agent-run-state-done run)))
       (should (= 1 calls))
       (should (eq 'error (che-agent-run-state-status run)))
       (should-not (che-session-summaries session))))))

(defun che-context-compaction-test--summary (&optional sections)
  "Return a summary in the contract's shape, over SECTIONS."
  (mapconcat (lambda (section)
               (format "## %s\nSomething decided.\n" section))
             (or sections che-context-summary-sections)
             "\n"))

;; ------------------------------------------------------------------
;; The summary contract
;; ------------------------------------------------------------------

(ert-deftest che-context-summary-contract-bounds-and-keeps-what-is-usable ()
  "A summary is bounded because it enters a request, and never silently empty.

Coverage is reported rather than enforced: the section list is what the prompt
asks for, not a schema the answer is measured against, so a summary that
answers in fewer sections is still the model's reading of the conversation and
is kept.  What must not happen is a summary longer than its bound entering the
next request, or an empty one standing in for the conversation."
  (let ((summary (che-context-compaction-test--summary)))
    ;; Trimmed, and otherwise left exactly as the model wrote it.
    (should (equal (string-trim summary)
                   (che-context-normalize-summary summary)))
    (should-not (che-context-summary-missing-sections summary)))
  ;; A section the prompt asked for and the model did not answer with is
  ;; reported, and the summary is kept anyway.
  (let ((partial (che-context-compaction-test--summary
                  (butlast che-context-summary-sections))))
    (should (equal (string-trim partial)
                   (che-context-normalize-summary partial)))
    (should (equal (list (car (last che-context-summary-sections)))
                   (che-context-summary-missing-sections partial))))
  ;; Nothing at all is not a summary: the caller keeps the digest instead.
  (should-not (che-context-normalize-summary nil))
  (should-not (che-context-normalize-summary "   \n" )))

(ert-deftest che-context-compaction-summary-has-an-independent-default-bound ()
  "A complete summary survives the short synthetic summary budget."
  (should (= 12000 (default-value 'che-context-compaction-summary-max-chars)))
  (let* ((che-context-summary-max-chars 80)
         (summary (replace-regexp-in-string
                   "Something decided." (make-string 200 ?x)
                   (che-context-compaction-test--summary)))
         (messages (list (make-che-message :role :user
                                            :content (make-string 1000 ?x))))
         (short (che-context--summary-message messages)))
    (should (> (length summary) 600))
    (should (equal (string-trim summary)
                   (che-context-normalize-summary summary)))
    (should-not (che-context-summary-missing-sections
                 (che-context-normalize-summary summary)))
    (should (<= (length (che-message-content short))
                (+ 80 (length "Earlier conversation summary:\n"))))))

(ert-deftest che-context-summary-contract-truncates-a-long-one ()
  "A summary longer than the bound is truncated, not refused."
  (let* ((long (replace-regexp-in-string
                "Something decided."
                (make-string 4000 ?x)
                (che-context-compaction-test--summary)))
         (bounded (che-context-normalize-summary long)))
    (should bounded)
    (should (<= (length bounded) che-context-compaction-summary-max-chars))
    (should (string-match-p "(summary truncated)" bounded))))

;; ------------------------------------------------------------------
;; What a summarizer is allowed to read
;; ------------------------------------------------------------------

(ert-deftest che-agent-summarizer-has-stable-creation-timestamps ()
  "A transient Session header cannot change merely because time advanced."
  (che-test-with-temp-dir
   (let* ((session (che-context-compaction-test--session 1 "timestamp"))
          (summarizer (che-agent--read-only-session session temp-dir))
          (header (json-encode (che-session--header-entry summarizer)))
          (later (time-add (current-time) 60)))
     (should (che-session-created-at summarizer))
     (should (che-session-updated-at summarizer))
     (cl-letf (((symbol-function 'current-time) (lambda () later)))
       (should (equal header (json-encode (che-session--header-entry summarizer))))))))

(ert-deftest che-agent-summarizer-is-rooted-at-the-dump-it-reads ()
  "The summarizer's route covers the dump, because that is all it needs.

A routed tool call replaces the file allow-list with the route's own effect
root, so a summarizer that inherited the user's project root had every read of
its own dump refused -- the precise stage could not read what it had just been
told to read."
  (che-test-with-temp-dir
   (let* ((che-scratch-directory (expand-file-name "scratch/" temp-dir))
          (che-session-directory temp-dir)
          (che-session-auto-save nil)
          (project (expand-file-name "project/" temp-dir))
          (session (che-context-compaction-test--session 4 "rooted")))
     (make-directory project t)
     (che-session-set-root-directory session project)
     (che-session-set-working-directory session project)
     (let* ((dump (che-context-dump-messages
                   session (che-session-messages session)))
            (dump-directory (file-name-as-directory
                             (file-truename (file-name-directory dump))))
            (summarizer (che-agent--read-only-session
                         session (file-name-directory (file-truename dump))))
            (che-tool-caller-current-session summarizer)
            (che-tool-caller-current-route nil))
       (let ((handle (che-work-target-ensure-active summarizer)))
         (when handle
           (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
           (should (che-session-store-handle-committed-p handle))
           (should-not (che-session-store-handle-reason handle))))
       (should (equal dump-directory
                      (file-name-as-directory
                       (che-work-target-active-root summarizer))))
       (should-not (equal (file-name-as-directory (file-truename project))
                          (file-name-as-directory
                           (che-work-target-active-root summarizer))))
       ;; The read tool, under that one root, reads the dump and reports both
       ;; the text and the whole file's own size.
       (let ((che-files-allowed-directories (list dump-directory)))
         (let ((result (che-files-read dump)))
           (should (string-match-p "message 1" (plist-get result :content)))
           (should (= (plist-get result :file-lines)
                      (plist-get result :lines)))))))))

(ert-deftest che-agent-summarizer-cannot-read-the-project-it-describes ()
  "Narrowing the summarizer to the dump keeps the user's tree out of reach."
  (che-test-with-temp-dir
   (let* ((che-scratch-directory (expand-file-name "scratch/" temp-dir))
          (che-session-directory temp-dir)
          (che-session-auto-save nil)
          (project (expand-file-name "project/" temp-dir))
          (session (che-context-compaction-test--session 4 "closed")))
     (make-directory project t)
     (with-temp-file (expand-file-name "secret.txt" project)
       (insert "do not summarize me"))
     (che-session-set-root-directory session project)
     (che-session-set-working-directory session project)
     (let* ((dump (che-context-dump-messages
                   session (che-session-messages session)))
            (dump-directory (file-name-as-directory
                             (file-truename (file-name-directory dump))))
            (summarizer (che-agent--read-only-session
                         session (file-name-directory (file-truename dump))))
            (che-tool-caller-current-session summarizer)
            (che-tool-caller-current-route nil))
       (let ((handle (che-work-target-ensure-active summarizer)))
         (when handle
           (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
           (should (che-session-store-handle-committed-p handle))
           (should-not (che-session-store-handle-reason handle))))
       (let ((che-files-allowed-directories
              (list (file-name-as-directory
                     (che-work-target-active-root summarizer)))))
         (should-error (che-files-read (expand-file-name "secret.txt" project))
                       :type 'error))))))

(ert-deftest che-context-the-summarizer-prompt-asks-for-every-section ()
  "The prompt has to say that an omitted heading is a failure.

Measured on a live provider: two summaries in a row answered one or two of the
six requested sections and left the rest out, which is the difference between a
summary that can replace a conversation and one that cannot.  The instruction now
says so, and names the file the conversation is in.
"
  (let ((prompt (che-context--summarization-system-prompt)))
    (dolist (section che-context-summary-sections)
      (should (string-match-p (regexp-quote (format "## %s" section)) prompt)))
    (should (string-match-p "failed summary" prompt))
    (should (string-match-p "read what you need" prompt))))

(provide 'test-che-context-compaction)
;;; test-che-context-compaction.el ends here
