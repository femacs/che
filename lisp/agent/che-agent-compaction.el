;;; che-agent-compaction.el --- Recover a request larger than the window -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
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
(require 'che-context)
(require 'che-event)
(require 'che-log)
(require 'che-session)
(require 'che-agent-types)


(declare-function che-agent-start "che-agent" (config))
(declare-function che-agent--emit "che-agent-loop"
                  (run type &rest arguments))
(declare-function che-agent--options-for-turn "che-agent-loop" (run))
(declare-function che-agent-run-state-run-id "che-agent-types" (run))
(declare-function che-agent-run-state-session "che-agent-types" (run))
(declare-function che-agent-run-state-provider "che-agent-types" (run))
(declare-function che-agent-run-state-model "che-agent-types" (run))
(declare-function che-context-budget-compaction-limit
                  "che-context-budget" (provider &optional model options overhead))
(declare-function che-context-budget--measure-tools "che-context-budget" ())

(declare-function che-agent--durable-intervention-p "che-agent-loop" (run))
(declare-function che-agent--observe-storage "che-agent-loop" (run handle stage))
(declare-function che-agent--intervention-boundary-id "che-agent-loop" (run boundary))
(declare-function che-agent--settle-intervention-boundary "che-agent-loop"
                  (run phase boundary next-action continuation base-id &rest references))
(declare-function che-agent-ending-p "che-agent" (run))
(declare-function che-agent-cancel "che-agent" (run))
(declare-function che-agent-add-cancel-function "che-agent" (run function))

(defgroup che-agent-compaction nil
  "Recovery from a request larger than the model window."
  :group 'chat)

(defcustom che-agent-overflow-recovery t
  "Whether an over-window request is compacted and retried once.

The retry is safe because the refused request executed nothing: a model
request has no side effects and tools run only after a turn completes.  The
only cost of the second attempt is its own tokens."
  :type 'boolean
  :group 'che-agent-compaction)

(defcustom che-agent-compaction-max-steps 6
  "Step limit for the run that writes a precise summary.

The summarizer reads a dumped conversation with read-only tools, so it needs
steps but not many; the bound is what keeps a confused summarizer from
spending the user's budget looking for something."
  :type 'integer
  :group 'che-agent-compaction)

(defconst che-agent-compaction-tool-ids
  '(files_read files_read_lines files_grep files_list)
  "The only tools a summarization run may use.

Reading is the whole job.  A summarizer holding write tools could change the
project while describing it, and nothing about summarizing needs that."
  )

(defvar che-agent--overflow-recoveries (make-hash-table :test 'equal)
  "Run ids that have already been recovered from an over-window request.

One attempt per run: a second attempt would re-summarize a conversation that
was just summarized and, if the estimate is simply wrong, refuse again."
  )

(defun che-agent-overflow-recovered-p (run)
  "Return non-nil when RUN has already been recovered from an overflow."
  (and run
       (gethash (che-agent-run-state-run-id run)
                che-agent--overflow-recoveries)))

(defun che-agent--mark-overflow-recovered (run)
  "Mark RUN as having used its one overflow recovery."
  (when run
    (puthash (che-agent-run-state-run-id run)
             t che-agent--overflow-recoveries)))

(defun che-agent--clear-overflow-recovery (run)
  "Forget RUN's overflow recovery marker."
  (when run
    (remhash (che-agent-run-state-run-id run)
             che-agent--overflow-recoveries)))

(defun che-agent--compaction-limit (run)
  "Return the compaction limit the request builder would use for RUN.

The same call the dispatcher makes, so the range recovered from is the range
the next request would have compacted anyway."
  (or (ignore-errors
        (che-context-budget-compaction-limit
         (che-agent-run-state-provider run)
         (che-agent-run-state-model run)
         (che-agent--options-for-turn run)
         (or (che-context-budget--measure-tools) 0)))
      ;; A model whose window cannot be read is no reason to skip recovery:
      ;; the fallback budget still shrinks the request, and the retry says
      ;; whether that was enough.
      che-context-max-tokens))

(defun che-agent--read-only-session (session readable-directory)
  "Return a transient summarizer session for SESSION.

The summarizer may read exactly one directory: READABLE-DIRECTORY, the one
holding the dump it was asked to summarize.  A routed tool call replaces the
file allow-list with the route's own effect root
\(`che-tool-caller--allowed-directories'), so a summarizer that inherited the
user's project root had every read of its own dump refused -- the precise stage
could not read what it had just been told to read.  Least privilege and
reachability are one requirement here, not two."
  (make-che-session
   :id (format "%s-compaction" (che-session-id session))
   :created-at (current-time)
   :updated-at (current-time)
   :name "context compaction"
   :model-id (che-session-model-id session)
   :model-name (che-session-model-name session)
   :tool-config (list :enabled-tools che-agent-compaction-tool-ids)
   :metadata (delq nil
                   (list (cons 'root-directory readable-directory)
                         (cons 'working-directory readable-directory)))))

(defun che-agent--compaction-message (id role content)
  "Return a compaction request message with ID, ROLE and CONTENT."
  (make-che-message :id id :role role :content content
                     :timestamp (current-time)))

(defun che-agent--commit-overflow-summary (run plan text kind report continuation)
  "Commit RUN's summary, then settle controls before CONTINUATION."
  (let* ((durable (che-agent--durable-intervention-p run))
         (base-id (format "%s:summary:%s"
                          (che-agent--intervention-boundary-id run 'before-model-request)
                          kind)))
    (when durable
      (setf (che-agent-run-state-intervention-continuation run) continuation
            (che-agent-run-state-intervention-boundary-id run) base-id))
    (che-agent--observe-storage
     run
     (che-context-persist-compaction
      (che-agent-run-state-session run) plan text kind
      (lambda (_entry)
        (unless (or (che-agent-ending-p run) (che-agent-run-state-cancelled run))
          (when report (funcall report))
          (unless (or (che-agent-ending-p run) (che-agent-run-state-cancelled run))
            (if durable
                (che-agent--settle-intervention-boundary
                 run 'next-request 'before-model-request 'dispatch-model continuation base-id)
              (funcall continuation))))))
     'compaction)))

(defun che-agent--precise-compaction (run plan dump digest on-done on-error)
  "Summarize PLAN for RUN's session while reading DUMP.

DIGEST is the crude summary already in place; ON-DONE receives the precise
summary text, ON-ERROR a reason.  The run is headless: its own event callback
collects one answer, so nothing reaches the user's transcript."
  (let* ((session (che-agent-run-state-session run))
         (transient (che-agent--read-only-session
                     session (file-name-directory (file-truename dump))))
         (finished nil)
         (fail (lambda (why)
                 (unless finished
                   (setq finished t)
                   (funcall on-error why)))))
    (condition-case err
        (let ((child (che-agent-start
         (list :provider (che-agent-run-state-provider run)
               :model (che-agent-run-state-model run)
               :messages
               (list (che-agent--compaction-message
                      "compact-system" :system
                      (che-context--summarization-system-prompt))
                     (che-agent--compaction-message
                      "compact-user" :user
                      (che-context-summarization-source-for-dump digest dump)))
               :session transient
               :transport 'sync
               :max-steps che-agent-compaction-max-steps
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
                     (let ((text (che-context-normalize-summary
                                  (plist-get event :content))))
                       (if (null text)
                           (funcall fail
                                    "the summarizer returned no summary in the required shape")
                         (che-agent--commit-overflow-summary
                          run plan text "overflow-precise"
                          (lambda ()
                            (che-agent--emit run 'compaction :stage 'overflow
                                             :repair "model-summary" :summary-chars (length text)))
                          (lambda ()
                            (unless finished
                              (setq finished t)
                              (funcall on-done text)))))))
                    (t (funcall fail
                                (format "the summarizer stopped: %s"
                                        (or (plist-get event :reason)
                                            "unknown")))))))))))
          (che-agent-add-cancel-function run (lambda () (che-agent-cancel child)))
          child)
      (error (funcall fail (error-message-string err))))))

(defun che-agent-recover-context-overflow (run on-retry on-fail)
  "Commit RUN's overflow digest before summarizing or requesting a retry."
  (let* ((session (che-agent-run-state-session run))
         (limit (and session (ignore-errors (che-agent--compaction-limit run))))
         (plan (and limit (che-context-compaction-plan session limit))))
    (if (null plan)
        (progn (funcall on-fail "there is no compactable prefix left") nil)
      (let* ((digest (che-context-digest-for-plan plan))
             (dump (che-context-dump-messages session (plist-get plan :messages))))
        (che-agent--commit-overflow-summary
         run plan digest "overflow"
         (lambda ()
           (che-agent--emit run 'compaction :stage 'overflow
                            :repair "deterministic-digest" :dump dump
                            :dropped (length (plist-get plan :messages))))
         (lambda ()
           (che-agent--precise-compaction
            run plan dump digest
            (lambda (_text)
              (unless (or (che-agent-ending-p run) (che-agent-run-state-cancelled run))
                (funcall on-retry)))
            (lambda (why)
              (unless (or (che-agent-ending-p run) (che-agent-run-state-cancelled run))
                (let ((base-id (format "%s:summary:fallback"
                                       (che-agent--intervention-boundary-id run 'before-model-request))))
                  (when (che-agent--durable-intervention-p run)
                    (setf (che-agent-run-state-intervention-continuation run) on-retry
                          (che-agent-run-state-intervention-boundary-id run) base-id))
                  (che-log "[AGENT] Precise compaction failed: %s" why)
                  (che-agent--emit run 'compaction :stage 'overflow
                                   :repair "deterministic-digest"
                                   :detail (truncate-string-to-width (format "%s" why) 200 nil nil t))
                  (unless (or (che-agent-ending-p run) (che-agent-run-state-cancelled run))
                    (if (che-agent--durable-intervention-p run)
                        (che-agent--settle-intervention-boundary
                         run 'next-request 'before-model-request 'dispatch-model on-retry base-id)
                      (funcall on-retry)))))))))
        t))))

(provide 'che-agent-compaction)
;;; che-agent-compaction.el ends here
