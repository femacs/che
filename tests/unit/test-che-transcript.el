;;; test-che-transcript.el --- Tests for che-transcript.el -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Unit tests for the typed transcript model: how a run's steps are derived
;; from messages, how the answer is told apart from the steps, and how the
;; foldable channels turn into a render plan.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'cl-lib)
(require 'che-transcript)

(defun test-che-transcript--message (role content &optional calls reasoning id)
  "Build a message with ROLE, CONTENT, CALLS, REASONING and ID."
  (let* ((message (make-che-message
                   :id (or id (che-session-new-message-id))
                   :role role
                   :content content
                   :tool-calls calls
                   :timestamp (current-time)))
         (category (pcase role
                     (:user 'user)
                     (:tool 'ai-progress)
                     (:assistant (if calls 'ai-progress 'ai-final))
                     (_ 'system-detail)))
         (work (pcase role
                 (:tool 'tool-result)
                 (:assistant (and calls 'message))
                 (_ nil))))
    (che-transcript-stamp message :category category :work work)
    (when reasoning
      (che-transcript-set-reasoning message reasoning))
    message))

(defun test-che-transcript--categories (parts)
  "Return the (CATEGORY . WORK) pairs of PARTS."
  (mapcar (lambda (part)
            (cons (plist-get part :category) (plist-get part :work)))
          parts))

;; ------------------------------------------------------------------
;; Telling a step apart from the answer
;; ------------------------------------------------------------------

(ert-deftest che-transcript-treats-text-shipped-with-tool-calls-as-a-step ()
  "Assistant prose that arrives alongside tool calls is progress, not an answer."
  (let* ((message (test-che-transcript--message
                   :assistant "Let me look at the file."
                   (list (list :id "c1" :name "read_file"
                               :arguments "{\"path\":\"a.el\"}"))))
         (parts (che-transcript-message-parts message)))
    (should (equal (test-che-transcript--categories parts)
                   '((ai-progress . message)
                     (ai-progress . tool-call))))
    (should-not (che-transcript-final-part-p (car parts)))))

(ert-deftest che-transcript-treats-text-without-tool-calls-as-the-answer ()
  "Assistant prose with no tool calls is the answer the run arrived at."
  (let* ((message (test-che-transcript--message :assistant "All done."))
         (parts (che-transcript-message-parts message)))
    (should (equal (test-che-transcript--categories parts) '((ai-final . nil))))
    (should (che-transcript-final-part-p (car parts)))))

(ert-deftest che-transcript-shows-durable-user-attachment-references ()
  "Reloaded user turns retain ordered attachments without rewriting prose."
  (let* ((digest (make-string 64 ?a))
         (attachment
          (che-content-part-create
           :type 'image :attachment-id digest :name "screen.png"
           :mime-type "image/png" :size 20 :sha256 digest))
         (message
          (make-che-message
           :id "with-image" :role :user :content "inspect"
           :content-parts (list (che-content-text-part "inspect") attachment)))
         (part (car (che-transcript-message-parts message))))
    (should (equal "inspect" (plist-get part :text)))
    (should (equal '(text image)
                   (mapcar #'che-content-part-type
                           (plist-get part :content-parts))))
    (should-not (string-match-p che-attachment-directory
                                (plist-get part :text)))))

(ert-deftest che-transcript-keeps-binary-only-assistant-answers ()
  "An assistant image is a visible answer even when it has no text projection."
  (let* ((digest (make-string 64 ?b))
         (image (che-content-part-create
                 :type 'image :attachment-id digest :name "result.png"
                 :mime-type "image/png" :size 8 :sha256 digest))
         (message
          (che-transcript-stamp
           (make-che-message
            :id "binary-answer" :role :assistant :content ""
            :content-parts (list image))
           :category 'ai-final))
         (parts (che-transcript-message-parts message)))
    (should (= 1 (length parts)))
    (should (eq 'ai-final (plist-get (car parts) :category)))
    (should (equal "" (plist-get (car parts) :text)))
    (should (equal (list image) (plist-get (car parts) :content-parts)))))

(ert-deftest che-transcript-keeps-mixed-assistant-part-order ()
  "Text and generated artifacts reach the renderer in provider order."
  (let* ((digest (make-string 64 ?c))
         (image (che-content-part-create
                 :type 'image :attachment-id digest :name "plot.png"
                 :mime-type "image/png" :size 8 :sha256 digest))
         (ordered (list (che-content-text-part "before") image
                        (che-content-text-part "after")))
         (message (make-che-message
                   :id "mixed-answer" :role :assistant
                   :content "beforeafter" :content-parts ordered))
         (part (car (che-transcript-message-parts message))))
    (should (equal ordered (plist-get part :content-parts)))
    (should (equal '(text image text)
                   (mapcar #'che-content-part-type
                           (plist-get part :content-parts))))))

(ert-deftest che-transcript-does-not-decide-final-by-position ()
  "A trailing step stays a step even when nothing follows it.

A last-one-wins rule would call the trailing message the answer, which is
how a run stopped at its step limit ends up impersonating a reply."
  (let* ((messages
          (list (test-che-transcript--message :user "go")
                (test-che-transcript--message :assistant "Answer first." nil)
                (test-che-transcript--message
                 :assistant "Still working."
                 (list (list :id "c9" :name "shell" :arguments "ls")))))
         (parts (che-transcript-parts messages))
         (finals (cl-remove-if-not #'che-transcript-final-part-p parts)))
    (should (equal (length finals) 1))
    (should (equal (plist-get (car finals) :text) "Answer first."))
    (should-not (che-transcript-final-part-p (car (last parts))))))

;; ------------------------------------------------------------------
;; Nothing is dropped
;; ------------------------------------------------------------------

(ert-deftest che-transcript-keeps-every-step-of-a-multi-step-run ()
  "Every step of a run survives, not just the last one.

This is the regression guard for displays that rendered a whole run into
one mutable region and so overwrote each step with the next."
  (let* ((messages
          (list (test-che-transcript--message :user "fix it")
                (test-che-transcript--message
                 :assistant "STEP-ONE reading the file."
                 (list (list :id "c1" :name "read_file" :arguments "a.el"))
                 "First I need the file.")
                (test-che-transcript--message :tool "contents of a.el")
                (test-che-transcript--message
                 :assistant "STEP-TWO patching it."
                 (list (list :id "c2" :name "write_file" :arguments "a.el"))
                 "Now I can patch.")
                (test-che-transcript--message :tool "wrote a.el")
                (test-che-transcript--message :assistant "FINAL it is fixed.")))
         (parts (che-transcript-parts messages))
         (texts (mapcar (lambda (part) (plist-get part :text)) parts)))
    (should (cl-find "STEP-ONE reading the file." texts :test #'equal))
    (should (cl-find "STEP-TWO patching it." texts :test #'equal))
    (should (cl-find "FINAL it is fixed." texts :test #'equal))
    (should (cl-find "First I need the file." texts :test #'equal))
    (should (cl-find "Now I can patch." texts :test #'equal))
    (should (equal (test-che-transcript--categories parts)
                   '((user . nil)
                     (ai-progress . thinking)
                     (ai-progress . message)
                     (ai-progress . tool-call)
                     (ai-progress . tool-result)
                     (ai-progress . thinking)
                     (ai-progress . message)
                     (ai-progress . tool-call)
                     (ai-progress . tool-result)
                     (ai-final . nil))))))

(ert-deftest che-transcript-orders-reasoning-before-the-text-it-produced ()
  "Reasoning comes before the prose and calls of the same step."
  (let* ((message (test-che-transcript--message
                   :assistant "Calling out."
                   (list (list :id "c1" :name "shell" :arguments "ls"))
                   "I should list the directory."))
         (parts (che-transcript-message-parts message)))
    (should (equal (mapcar (lambda (part) (plist-get part :work)) parts)
                   '(thinking message tool-call)))))

(ert-deftest che-transcript-gives-each-part-of-a-message-its-own-key ()
  "Parts need distinct keys so fold groups stay put as a run grows."
  (let* ((message (test-che-transcript--message
                   :assistant "text"
                   (list (list :id "c1" :name "a") (list :id "c2" :name "b"))
                   "reasoning"))
         (keys (mapcar (lambda (part) (plist-get part :key))
                       (che-transcript-message-parts message))))
    (should (equal (length keys) 4))
    (should (equal (length (delete-dups (copy-sequence keys))) 4))))

(ert-deftest che-transcript-skips-blank-content ()
  "A step that only called tools contributes no empty prose part."
  (let* ((message (test-che-transcript--message
                   :assistant "   "
                   (list (list :id "c1" :name "shell" :arguments "ls"))))
         (parts (che-transcript-message-parts message)))
    (should (equal (test-che-transcript--categories parts)
                   '((ai-progress . tool-call))))))

;; ------------------------------------------------------------------
;; Reasoning storage
;; ------------------------------------------------------------------

(ert-deftest che-transcript-reasoning-round-trips-through-a-session ()
  "Reasoning stored on a message survives a save and reload.

Message metadata goes through JSON, so this also pins that the value
comes back as a usable string rather than a mangled symbol."
  (let* ((session (che-session-create "transcript-reasoning"))
         (message (test-che-transcript--message
                   :assistant "done" nil "the reasoning text")))
    (che-session-add-message session message)
    (che-session-save session)
    (let* ((loaded (che-session-load (che-session-id session)))
           (restored (car (last (che-session-messages loaded)))))
      (should (equal (che-transcript-reasoning restored) "the reasoning text")))))

(ert-deftest che-transcript-ignores-blank-reasoning ()
  "Whitespace is not reasoning and must not create an empty part."
  (let ((message (test-che-transcript--message :assistant "done" nil "   ")))
    (should-not (che-transcript-reasoning message))
    (should (equal (test-che-transcript--categories
                    (che-transcript-message-parts message))
                   '((ai-final . nil))))))

;; ------------------------------------------------------------------
;; Explicit structure
;; ------------------------------------------------------------------

(ert-deftest che-transcript-stamp-survives-a-reload ()
  "Turn, step, category and work come back usable after a save.

Message metadata goes through JSON, which stringifies symbols and
numbers, so this pins the coercion on the way back in."
  (let* ((session (che-session-create "transcript-stamp"))
         (message (test-che-transcript--message :assistant "step text")))
    (che-transcript-stamp message :turn 3 :step 2
                           :category 'ai-progress :work 'message)
    (che-session-add-message session message)
    (che-session-save session)
    (let* ((loaded (che-session-load (che-session-id session)))
           (restored (car (last (che-session-messages loaded)))))
      (should (equal (che-transcript-turn restored) 3))
      (should (equal (che-transcript-step restored) 2))
      (should (eq (che-transcript-category restored) 'ai-progress))
      (should (eq (che-transcript-work restored) 'message)))))

(ert-deftest che-transcript-category-is-only-explicit-structure ()
  "A stamped step stays a step even with no tool calls on the message."
  (let ((message (test-che-transcript--message :assistant "still working")))
    (che-transcript-stamp message :category 'ai-progress :work 'message)
    (let ((parts (che-transcript-message-parts message)))
      (should (equal (test-che-transcript--categories parts)
                     '((ai-progress . message))))
      (should-not (che-transcript-final-part-p (car parts))))))

(ert-deftest che-transcript-does-not-infer-structure-from-role ()
  "An unstamped message has no transcript category or work kind."
  (let ((message (make-che-message
                  :id "unstamped" :role :assistant :content "text"
                  :tool-calls '((:name "read")))))
    (should-not (che-transcript-category message))
    (should-not (che-transcript-work message))))

(ert-deftest che-transcript-parts-carry-their-turn-and-step ()
  "A part knows which turn and step it came from."
  (let ((message (test-che-transcript--message :tool "output")))
    (che-transcript-stamp message :turn 2 :step 4
                           :category 'ai-progress :work 'tool-result)
    (let ((part (car (che-transcript-message-parts message))))
      (should (equal (plist-get part :turn) 2))
      (should (equal (plist-get part :step) 4)))))

(ert-deftest che-transcript-projects-structured-tool-result-format ()
  (let ((message (test-che-transcript--message
                  :tool "- status: opened\n")))
    (setf (che-message-metadata message) '(:content-format mdp))
    (che-transcript-stamp message :category 'ai-progress :work 'tool-result)
    (let ((part (car (che-transcript-message-parts message))))
      (should (eq 'mdp (plist-get part :content-format))))))

;; ------------------------------------------------------------------
;; Turn grouping
;; ------------------------------------------------------------------

(ert-deftest che-transcript-turns-groups-a-question-its-steps-and-its-answer ()
  "A turn record holds one question, its ordered steps, and one answer."
  (let* ((question (test-che-transcript--message :user "fix it"))
         (step-one (test-che-transcript--message
                    :assistant "reading"
                    (list (list :id "c1" :name "read_file"))))
         (result (test-che-transcript--message :tool "contents"))
         (answer (test-che-transcript--message :assistant "fixed")))
    (che-transcript-stamp question :turn 1 :step 0 :category 'user)
    (che-transcript-stamp step-one :turn 1 :step 1
                           :category 'ai-progress :work 'message)
    (che-transcript-stamp result :turn 1 :step 1
                           :category 'ai-progress :work 'tool-result)
    (che-transcript-stamp answer :turn 1 :step 2 :category 'ai-final)
    (let* ((turns (che-transcript-turns
                   (list question step-one result answer)))
           (turn (car turns)))
      (should (equal (length turns) 1))
      (should (equal (plist-get turn :turn) 1))
      (should (eq (plist-get turn :question) question))
      (should (eq (plist-get turn :answer) answer))
      (should (equal (length (plist-get turn :steps)) 1))
      (should (equal (plist-get (car (plist-get turn :steps)) :step) 1))
      (should (equal (plist-get (car (plist-get turn :steps)) :messages)
                     (list step-one result))))))

(ert-deftest che-transcript-turns-orders-steps-ascending ()
  "Steps of a turn come back in the order the run took them."
  (let ((messages
         (list (test-che-transcript--message :user "go")
               (test-che-transcript--message :assistant "second" nil nil "b")
               (test-che-transcript--message :assistant "first" nil nil "a"))))
    (che-transcript-stamp (nth 0 messages) :turn 1 :step 0 :category 'user)
    (che-transcript-stamp (nth 1 messages) :turn 1 :step 2
                           :category 'ai-progress :work 'message)
    (che-transcript-stamp (nth 2 messages) :turn 1 :step 1
                           :category 'ai-progress :work 'message)
    (let ((steps (plist-get (car (che-transcript-turns messages)) :steps)))
      (should (equal (mapcar (lambda (step) (plist-get step :step)) steps)
                     '(1 2))))))

(ert-deftest che-transcript-turns-rejects-missing-structure ()
  "Turn grouping never reconstructs missing structure from message order."
  (let ((message (test-che-transcript--message :user "one")))
    (should-error (che-transcript-turns (list message))
                  :type 'error)))

;; ------------------------------------------------------------------
;; Request projection
;; ------------------------------------------------------------------

(ert-deftest che-transcript-model-messages-drops-display-only-records ()
  "Command replies, shell output and notices stay out of the context.

They are stored and shown, which is the point of keeping a full record,
but sending them back would feed the model the client's own chrome."
  (let ((reply (test-che-transcript--message :system "Working directory: /tmp"))
        (output (test-che-transcript--message :system "total 0"))
        (notice (test-che-transcript--message :system "Session restored"))
        (question (test-che-transcript--message :user "hello"))
        (answer (test-che-transcript--message :assistant "hi")))
    (che-transcript-stamp reply :category 'command-reply)
    (che-transcript-stamp output :category 'shell-output)
    (che-transcript-stamp notice :category 'system-detail)
    (let ((kept (che-transcript-model-messages
                 (list question reply output notice answer))))
      (should (equal kept (list question answer))))))

(ert-deftest che-transcript-model-messages-keeps-steps-and-tool-results ()
  "The run's own steps stay in context; the model needs its working set."
  (let* ((step (test-che-transcript--message
                :assistant "reading" (list (list :id "c1" :name "read_file"))))
         (result (test-che-transcript--message :tool "contents"))
         (messages (list step result)))
    (should (equal (che-transcript-model-messages messages) messages))))

(ert-deftest che-transcript-model-messages-keeps-request-system-messages ()
  "A request-only system message stays in context.

A system prompt and a compaction summary are request records, not transcript
parts.  They therefore carry no transcript category."
  (let* ((prompt (make-che-message :role :system :content "You are a helper."))
         (summary (make-che-message :role :system
                                     :content "Earlier: we fixed a."))
         (messages (list prompt summary)))
    (should (equal (che-transcript-model-messages messages) messages))))

(ert-deftest che-transcript-reasoning-never-reaches-a-request ()
  "Reasoning is stored on a step but absent from what a request carries."
  (let* ((message (test-che-transcript--message
                   :assistant "answer" nil "private deliberation"))
         (formatted (che-llm--format-messages
                     (che-transcript-model-messages (list message))))
         (rendered (format "%S" formatted)))
    (should (che-transcript-reasoning message))
    (should-not (string-match-p "private deliberation" rendered))))

;; ------------------------------------------------------------------
;; Channels
;; ------------------------------------------------------------------

(ert-deftest che-transcript-channel-groups-calls-with-their-results ()
  "A tool call and its result share one channel so they fold together."
  (let ((call (car (che-transcript-message-parts
                    (test-che-transcript--message
                     :assistant "" (list (list :id "c1" :name "shell"))))))
        (result (car (che-transcript-message-parts
                      (test-che-transcript--message :tool "output")))))
    (should (eq (che-transcript-channel call) 'tool-work))
    (should (eq (che-transcript-channel result) 'tool-work))))

(ert-deftest che-transcript-never-folds-the-answer-or-the-user ()
  "The answer and the prompt are not channels, so nothing can hide them."
  (let ((final (car (che-transcript-message-parts
                     (test-che-transcript--message :assistant "answer"))))
        (user (car (che-transcript-message-parts
                    (test-che-transcript--message :user "prompt")))))
    (should-not (che-transcript-channel final))
    (should-not (che-transcript-channel user))))

(ert-deftest che-transcript-interim-prose-is-italic-and-the-answer-is-not ()
  "Progress prose is marked italic; the answer reads as ordinary text."
  (let ((interim (car (che-transcript-message-parts
                       (test-che-transcript--message
                        :assistant "step" (list (list :id "c" :name "t"))))))
        (final (car (che-transcript-message-parts
                     (test-che-transcript--message :assistant "answer")))))
    (should (eq (che-transcript-part-face interim) 'che-transcript-interim))
    (should-not (che-transcript-part-face final))))

;; ------------------------------------------------------------------
;; Render plan
;; ------------------------------------------------------------------

(defun test-che-transcript--plan-types (plan)
  "Return a readable shape of PLAN."
  (mapcar (lambda (instruction)
            (if (eq (plist-get instruction :type) 'fold-row)
                (list 'fold (plist-get instruction :channel)
                      (plist-get instruction :count)
                      (plist-get instruction :open))
              (list 'part (plist-get (plist-get instruction :part) :text))))
          plan))

(ert-deftest che-transcript-plan-hides-a-collapsed-run-behind-one-row ()
  "A collapsed channel contributes a single summary row and no parts."
  (let* ((che-transcript-fold-styles '((thinking . collapsed)))
         (messages (list (test-che-transcript--message
                          :assistant "answer" nil "thought one")))
         (plan (che-transcript-plan (che-transcript-parts messages))))
    (should (equal (test-che-transcript--plan-types plan)
                   '((fold thinking 1 nil)
                     (part "answer"))))))

(ert-deftest che-transcript-plan-shows-a-group-the-reader-opened ()
  "Naming a group in OPENED-GROUPS reveals its parts and flips the row."
  (let* ((che-transcript-fold-styles '((thinking . collapsed)))
         (parts (che-transcript-parts
                 (list (test-che-transcript--message
                        :assistant "answer" nil "thought one"))))
         (group (plist-get (car (che-transcript-plan parts)) :group))
         (plan (che-transcript-plan parts (list group))))
    (should group)
    (should (equal (test-che-transcript--plan-types plan)
                   '((fold thinking 1 t)
                     (part "thought one")
                     (part "answer"))))))

(ert-deftest che-transcript-plan-expanded-style-adds-no-row ()
  "An expanded channel shows everything with no chrome at all."
  (let* ((che-transcript-fold-styles '((thinking . expanded)))
         (plan (che-transcript-plan
                (che-transcript-parts
                 (list (test-che-transcript--message
                        :assistant "answer" nil "thought one"))))))
    (should (equal (test-che-transcript--plan-types plan)
                   '((part "thought one")
                     (part "answer"))))))

(ert-deftest che-transcript-plan-latest-expanded-keeps-only-the-newest ()
  "With `latest-expanded' the newest part of a channel stays in place."
  (let* ((che-transcript-fold-styles '((thinking . latest-expanded)
                                        (tool-work . expanded)
                                        (interim . expanded)))
         (messages
          (list (test-che-transcript--message
                 :assistant "step one"
                 (list (list :id "c1" :name "t")) "old thought")
                (test-che-transcript--message
                 :assistant "answer" nil "new thought")))
         (plan (che-transcript-plan (che-transcript-parts messages)))
         (shape (test-che-transcript--plan-types plan)))
    (should (member '(fold thinking 1 nil) shape))
    (should (member '(part "new thought") shape))
    (should-not (member '(part "old thought") shape))))

(ert-deftest che-transcript-plan-keeps-runs-of-one-channel-separate ()
  "Two runs of the same channel get their own rows rather than merging."
  (let* ((che-transcript-fold-styles '((thinking . collapsed)
                                        (interim . expanded)
                                        (tool-work . expanded)))
         (messages
          (list (test-che-transcript--message
                 :assistant "step one"
                 (list (list :id "c1" :name "t")) "thought one")
                (test-che-transcript--message
                 :assistant "answer" nil "thought two")))
         (plan (che-transcript-plan (che-transcript-parts messages)))
         (rows (cl-remove-if-not
                (lambda (instruction) (eq (plist-get instruction :type) 'fold-row))
                plan)))
    (should (equal (length rows) 2))
    (should (cl-every (lambda (row) (eq (plist-get row :channel) 'thinking)) rows))))

(ert-deftest che-transcript-fold-row-text-reports-channel-and-count ()
  "The summary row says what is hidden and how much of it."
  (should (equal (che-transcript-fold-row-text
                  (list :type 'fold-row :channel 'thinking :count 3 :open nil))
                 "▸ Thinking · 3"))
  (should (equal (che-transcript-fold-row-text
                  (list :type 'fold-row :channel 'tool-work :count 1 :open t))
                 "▾ Tool work · 1")))

(ert-deftest che-transcript-tool-call-label-names-the-arguments ()
  "A reader wants to see which file, not the shape of the transport."
  (should (equal (che-transcript-tool-call-label
                  '(:name "files_read" :arguments (("path" . "config.el"))))
                 "files_read path=config.el"))
  (should (equal (che-transcript-tool-call-label
                  '(:name "shell" :arguments (("command" . "ls") ("cwd" . "/tmp"))))
                 "shell command=ls cwd=/tmp")))

(ert-deftest che-transcript-tool-call-label-survives-odd-arguments ()
  "Arguments are not always a mapping, and a label is still wanted."
  (should (equal (che-transcript-tool-call-label '(:name "ping")) "ping"))
  (should (equal (che-transcript-tool-call-label
                  '(:name "ping" :arguments ""))
                 "ping"))
  (should (string-prefix-p "ping "
                           (che-transcript-tool-call-label
                            '(:name "ping" :arguments "raw text")))))

(ert-deftest che-transcript-tool-call-label-shortens-a-long-value ()
  "A label is one line, so a large argument cannot take the whole row."
  (let ((label (che-transcript-tool-call-label
                `(:name "write"
                  :arguments (("body" . ,(make-string 400 ?x)))))))
    (should (< (length label) 120))
    (should (string-match-p "\\.\\.\\." label))))

;; ------------------------------------------------------------------
;; Step timing
;; ------------------------------------------------------------------

(defun test-che-transcript--timed-message (role content seconds
                                                &optional category work)
  "Build a message stamped SECONDS after a fixed epoch."
  (let ((message (make-che-message
                  :id (che-session-new-message-id)
                  :role role
                  :content content
                  :timestamp (seconds-to-time seconds))))
    (when (or category work)
      (che-transcript-stamp message :category category :work work))
    message))

(ert-deftest che-transcript-format-duration ()
  "Durations read short under a minute and minutes-and-seconds over."
  (should (equal (che-transcript--format-duration nil) nil))
  (should (equal (che-transcript--format-duration 4.24) "4.2s"))
  (should (equal (che-transcript--format-duration 45) "45s"))
  (should (equal (che-transcript--format-duration 125) "2m 05s")))

(ert-deftest che-transcript-fold-row-carries-the-runs-wall-time ()
  "A fold row says how long its run took, measured from the previous part."
  (let* ((question (test-che-transcript--timed-message :user "look" 1000))
         (step (test-che-transcript--timed-message
                :assistant "on it" 1005 'ai-progress 'tool-call))
         (answer (test-che-transcript--timed-message
                  :assistant "done" 1008))
         (plan (che-transcript-plan
                (che-transcript-parts (list question step answer))))
         (row (seq-find (lambda (instruction)
                          (eq (plist-get instruction :type) 'fold-row))
                        plan)))
    (should row)
    (should (= (plist-get row :duration) 5.0))
    (should (string-match-p
             "5.0s" (che-transcript-fold-row-text row)))))

(ert-deftest che-transcript-first-run-shows-no-duration ()
  "Nothing precedes the first run, so there is nothing to measure against."
  (let* ((step (test-che-transcript--timed-message
                :assistant "on it" 1000 'ai-progress 'tool-call))
         (plan (che-transcript-plan (che-transcript-parts (list step))))
         (row (car plan)))
    (should (eq (plist-get row :type) 'fold-row))
    (should (null (plist-get row :duration)))))

(ert-deftest che-transcript-turn-outcome-never-folds-and-never-feeds ()
  "A run's terminal marker always shows and is never sent to the model."
  (let* ((marker (test-che-transcript--timed-message
                  :system "✓ Completed · 2m · 3 steps" 1000
                  'turn-outcome nil))
         (parts (che-transcript-parts (list marker)))
         (plan (che-transcript-plan parts)))
    (should (= (length parts) 1))
    (should (equal (plist-get (car parts) :category) 'turn-outcome))
    (should (equal (che-transcript-part-label (car parts)) "Outcome"))
    (should (null (che-transcript-channel (car parts))))
    (should-not (seq-find (lambda (instruction)
                            (eq (plist-get instruction :type) 'fold-row))
                          plan))
    (should-not (che-transcript-model-message-p marker))))

(provide 'test-che-transcript)
;;; test-che-transcript.el ends here
