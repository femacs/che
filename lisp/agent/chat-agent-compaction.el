;;; chat-agent-compaction.el --- Recover a request larger than the window -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Compaction that has to work when it is already too late: the provider has
;; refused the request for exceeding the window, so nothing was executed and
;; the conversation is still whole.
;;
;; The recovery is two stages, and the order is the point.
;;
;; First the deterministic digest is persisted.  It is local, it cannot fail,
;; and it is small, so the retry can no longer be refused for the same reason.
;; Whatever else happens after this, the turn is recoverable.
;;
;; Then the model is asked for a precise summary of the same range.  It cannot
;; be sent the conversation that overflowed the window, so the conversation is
;; dumped to a file and the model reads what it needs with read-only file
;; tools.  A precise summary replaces the digest; if this stage fails, the
;; digest stays and the retry happens anyway.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'chat-context)
(require 'chat-event)
(require 'chat-log)
(require 'chat-session)


(declare-function chat-agent-start "chat-agent" (config))
(declare-function chat-agent--emit "chat-agent-loop"
                  (run type &rest arguments))
(declare-function chat-agent--options-for-turn "chat-agent-loop" (run))
(declare-function chat-agent-run-state-run-id "chat-agent-types" (run))
(declare-function chat-agent-run-state-session "chat-agent-types" (run))
(declare-function chat-agent-run-state-provider "chat-agent-types" (run))
(declare-function chat-agent-run-state-model "chat-agent-types" (run))
(declare-function chat-context-budget-compaction-limit
                  "chat-context-budget" (provider &optional model options overhead))
(declare-function chat-context-budget--measure-tools "chat-context-budget" ())

(defgroup chat-agent-compaction nil
  "Recovery from a request larger than the model window."
  :group 'chat)

(defcustom chat-agent-overflow-recovery t
  "Whether an over-window request is compacted and retried once.

The retry is safe because the refused request executed nothing: a model
request has no side effects and tools run only after a turn completes.  The
only cost of the second attempt is its own tokens."
  :type 'boolean
  :group 'chat-agent-compaction)

(defcustom chat-agent-compaction-max-steps 6
  "Step limit for the run that writes a precise summary.

The summarizer reads a dumped conversation with read-only tools, so it needs
steps but not many; the bound is what keeps a confused summarizer from
spending the user's budget looking for something."
  :type 'integer
  :group 'chat-agent-compaction)

(defconst chat-agent-compaction-tool-ids
  '(files_read files_read_lines files_grep files_list)
  "The only tools a summarization run may use.

Reading is the whole job.  A summarizer holding write tools could change the
project while describing it, and nothing about summarizing needs that."
  )

(defvar chat-agent--overflow-recoveries (make-hash-table :test 'equal)
  "Run ids that have already been recovered from an over-window request.

One attempt per run: a second attempt would re-summarize a conversation that
was just summarized and, if the estimate is simply wrong, refuse again."
  )

(defun chat-agent-overflow-recovered-p (run)
  "Return non-nil when RUN has already been recovered from an overflow."
  (and run
       (gethash (chat-agent-run-state-run-id run)
                chat-agent--overflow-recoveries)))

(defun chat-agent--mark-overflow-recovered (run)
  "Mark RUN as having used its one overflow recovery."
  (when run
    (puthash (chat-agent-run-state-run-id run)
             t chat-agent--overflow-recoveries)))

(defun chat-agent--clear-overflow-recovery (run)
  "Forget RUN's overflow recovery marker."
  (when run
    (remhash (chat-agent-run-state-run-id run)
             chat-agent--overflow-recoveries)))

(defun chat-agent--compaction-limit (run)
  "Return the compaction limit the request builder would use for RUN.

The same call the dispatcher makes, so the range recovered from is the range
the next request would have compacted anyway."
  (or (ignore-errors
        (chat-context-budget-compaction-limit
         (chat-agent-run-state-provider run)
         (chat-agent-run-state-model run)
         (chat-agent--options-for-turn run)
         (or (chat-context-budget--measure-tools) 0)))
      ;; A model whose window cannot be read is no reason to skip recovery:
      ;; the fallback budget still shrinks the request, and the retry says
      ;; whether that was enough.
      chat-context-max-tokens))

(defun chat-agent--read-only-session (session readable-directory)
  "Return a transient summarizer session for SESSION.

The summarizer may read exactly one directory: READABLE-DIRECTORY, the one
holding the dump it was asked to summarize.  A routed tool call replaces the
file allow-list with the route's own effect root
\(`chat-tool-caller--allowed-directories'), so a summarizer that inherited the
user's project root had every read of its own dump refused -- the precise stage
could not read what it had just been told to read.  Least privilege and
reachability are one requirement here, not two."
  (make-chat-session
   :id (format "%s-compaction" (chat-session-id session))
   :name "context compaction"
   :model-id (chat-session-model-id session)
   :model-name (chat-session-model-name session)
   :tool-config (list :enabled-tools chat-agent-compaction-tool-ids)
   :metadata (delq nil
                   (list (cons 'root-directory readable-directory)
                         (cons 'working-directory readable-directory)))))

(defun chat-agent--compaction-message (id role content)
  "Return a compaction request message with ID, ROLE and CONTENT."
  (make-chat-message :id id :role role :content content
                     :timestamp (current-time)))

(defun chat-agent--precise-compaction (run plan dump digest on-done on-error)
  "Summarize PLAN for RUN's session while reading DUMP.

DIGEST is the crude summary already in place; ON-DONE receives the precise
summary text, ON-ERROR a reason.  The run is headless: its own event callback
collects one answer, so nothing reaches the user's transcript."
  (let* ((session (chat-agent-run-state-session run))
         (transient (chat-agent--read-only-session
                     session (file-name-directory (file-truename dump))))
         (finished nil)
         (fail (lambda (why)
                 (unless finished
                   (setq finished t)
                   (funcall on-error why)))))
    (condition-case err
        (chat-agent-start
         (list :provider (chat-agent-run-state-provider run)
               :model (chat-agent-run-state-model run)
               :messages
               (list (chat-agent--compaction-message
                      "compact-system" :system
                      (chat-context--summarization-system-prompt))
                     (chat-agent--compaction-message
                      "compact-user" :user
                      (chat-context-summarization-source-for-dump digest dump)))
               :session transient
               :transport 'sync
               :max-steps chat-agent-compaction-max-steps
               :task-title "context compaction"
               :on-event
               (lambda (event)
                 ;; A transport error is an outcome too.  Ignoring it left the
                 ;; recovery silent: it had neither retried nor failed, and the
                 ;; turn depended on a callback that would never come.
                 (when (eq (plist-get event :type) 'error)
                   (funcall fail
                            (format "the summarizer could not be reached: %s"
                                    (or (plist-get event :message)
                                        (plist-get event :reason)
                                        "unknown"))))
                 (when (eq (plist-get event :type) 'agent-end)
                   (cond
                    (finished nil)
                    ((eq (plist-get event :status) 'completed)
                     (let ((text (chat-context-normalize-summary
                                  (plist-get event :content))))
                       (if (null text)
                           (funcall fail
                                    "the summarizer returned no summary in the required shape")
                         (setq finished t)
                         (chat-context-persist-compaction
                          session plan text "overflow-precise")
                         (funcall on-done text))))
                    (t (funcall fail
                                (format "the summarizer stopped: %s"
                                        (or (plist-get event :reason)
                                            "unknown")))))))))
      (error (funcall fail (error-message-string err))))))

(defun chat-agent-recover-context-overflow (run on-retry on-fail)
  "Compact RUN's session for an over-window request, then call ON-RETRY.

ON-RETRY is called once a summary is in place, precise or crude.  ON-FAIL is
called when nothing could be compacted at all, in which case a retry would
repeat the same refusal and the caller must fail the turn instead."
  (let* ((session (chat-agent-run-state-session run))
         (limit (and session (ignore-errors (chat-agent--compaction-limit run))))
         (plan (and limit (chat-context-compaction-plan session limit))))
    (cond
     ((null plan)
      (funcall on-fail "there is no compactable prefix left")
      nil)
     (t
      (let* ((digest (chat-context-digest-for-plan plan))
             (dump (chat-context-dump-messages session
                                               (plist-get plan :messages))))
        ;; Crude first: from here the retry cannot be refused the same way.
        (chat-context-persist-compaction session plan digest "overflow")
        (chat-agent--emit run 'compaction
                          :stage 'overflow
                          :repair "deterministic-digest"
                          :dump dump
                          :dropped (length (plist-get plan :messages)))
        (chat-agent--precise-compaction
         run plan dump digest
         (lambda (text)
           (chat-agent--emit run 'compaction
                             :stage 'overflow
                             :repair "model-summary"
                             :summary-chars (length text))
           (funcall on-retry))
         (lambda (why)
           (chat-log "[AGENT] Precise compaction failed: %s" why)
           (chat-agent--emit run 'compaction
                             :stage 'overflow
                             :repair "deterministic-digest"
                             :detail (truncate-string-to-width
                                      (format "%s" why) 200 nil nil t))
           (funcall on-retry)))
        t)))))

(provide 'chat-agent-compaction)
;;; chat-agent-compaction.el ends here
