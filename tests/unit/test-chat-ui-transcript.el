;;; test-chat-ui-transcript.el --- Transcript rendering and folding -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors

;; Author: chat.el contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A run reasons, calls a tool, reads the result, reasons again, and only
;; then answers.  The display used to draw all of that into one mutable
;; region, so each step was deleted to make room for the next and the
;; reader was left with a question at the top, an answer at the bottom,
;; and nothing in between.
;;
;; These tests are about what is on screen, not about what is stored --
;; the record was already complete while the screen was not.  So they run
;; a real agent loop against a stub provider and then read the buffer.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'chat-ui)
(require 'chat-transcript)

(defun chat-ui-transcript-test--register-tool ()
  "Register the tool the stubbed run calls."
  (chat-test-register-tool
   (make-chat-forged-tool
    :id 'demo_tool
    :name "Demo Tool"
    :description "Echo one argument"
    :language 'elisp
    :parameters '((:name "input" :type "string" :required t))
    :compiled-function (lambda (input) (format "echo:%s" input))
    :is-active t
    :usage-count 0)))

(defmacro chat-ui-transcript-test--with-run (bindings &rest body)
  "Run a two-step agent turn, then evaluate BODY in the chat buffer.

BINDINGS may set `responses' to override what the stub provider returns.
The default is a first step that calls a tool while also saying something,
and a second step that answers."
  (declare (indent 1))
  `(chat-test-with-temp-dir
    (let* ((chat-session-directory temp-dir)
           (chat-tool-forge--registry (make-hash-table :test 'eq))
           (session (chat-session-create "Transcript Session" 'kimi))
           (responses
            (list
             '(:content "Looking that up now.\n\n- tool_call:\n  - name: demo_tool\n  - arguments:\n    - input: hi")
             '(:content "The answer is 42.")))
           ,@bindings)
      (chat-ui-transcript-test--register-tool)
      (chat-session-add-message
       session
       (chat-transcript-stamp
        (make-chat-message :id "user-1" :role :user
                           :content "Use a tool"
                           :timestamp (current-time))
        :turn 1 :step 0 :category 'user))
      (with-temp-buffer
        (setq-local chat--current-session session)
        (chat-ui-setup-buffer session)
        (cl-letf (((symbol-function 'chat-llm-request-async)
                   (lambda (_model _messages success _error _options)
                     (funcall success (pop responses))
                     'request-handle)))
          (chat-ui--get-response-sync))
        ,@body))))

(defun chat-ui-transcript-test--visible ()
  "Return the conversation area as a string."
  (buffer-substring-no-properties chat-ui--conversation-start
                                  chat-ui--messages-end))

(defun chat-ui-transcript-test--count (needle)
  "Return how many times NEEDLE appears in the conversation area."
  (let ((text (chat-ui-transcript-test--visible))
        (start 0)
        (count 0))
    (while (string-match (regexp-quote needle) text start)
      (setq count (1+ count)
            start (match-end 0)))
    count))

(defun chat-ui-transcript-test--fold-groups ()
  "Return the fold group keys on screen, in order."
  (let ((position chat-ui--conversation-start)
        groups)
    (while (and position (< position chat-ui--messages-end))
      (when-let ((group (get-text-property position 'chat-ui-fold-group)))
        (unless (member group groups)
          (push group groups)))
      (setq position (next-single-property-change
                      position 'chat-ui-fold-group nil chat-ui--messages-end)))
    (nreverse groups)))

(defun chat-ui-transcript-test--face-of (needle)
  "Return the face covering the first occurrence of NEEDLE."
  (save-excursion
    (goto-char chat-ui--conversation-start)
    (when (search-forward needle chat-ui--messages-end t)
      (get-text-property (match-beginning 0) 'face))))

(defun chat-ui-transcript-test--faces-of-all (needle)
  "Return the faces covering every occurrence of NEEDLE."
  (let (faces)
    (save-excursion
      (goto-char (point-min))
      (while (search-forward needle nil t)
        (let ((face (get-text-property (match-beginning 0) 'face)))
          (push (if (listp face) face (list face)) faces))))
    (nreverse faces)))

;; ------------------------------------------------------------------
;; Nothing is thrown away
;; ------------------------------------------------------------------

(ert-deftest chat-ui-transcript-keeps-an-intermediate-step-on-screen ()
  "The prose of a step survives the step that follows it.

This is the whole complaint: the question stayed at the top, the answer
arrived at the bottom, and everything the run did in between was gone."
  (chat-ui-transcript-test--with-run ()
    (let ((visible (chat-ui-transcript-test--visible)))
      (should (string-match-p "Use a tool" visible))
      (should (string-match-p "Looking that up now" visible))
      (should (string-match-p "The answer is 42" visible)))))

(ert-deftest chat-ui-transcript-never-shows-hidden-json-tool-syntax ()
  "The current transcript contains no obsolete JSON text-call syntax."
  (chat-ui-transcript-test--with-run ()
    (should-not (string-match-p "function_call"
                                (chat-ui-transcript-test--visible)))))

(ert-deftest chat-ui-transcript-draws-the-answer-once ()
  "The answer is recorded and also arrives as the finished response.

Drawing both would show it twice."
  (chat-ui-transcript-test--with-run ()
    (should (= (chat-ui-transcript-test--count "The answer is 42.") 1))))

(ert-deftest chat-ui-transcript-survives-being-reopened ()
  "Reopening a session shows what the run showed.

The screen is drawn from the record, so a reload cannot show less than
the live run did -- which it did when the live run kept its steps in a
buffer region and the record was never read back."
  (chat-ui-transcript-test--with-run ()
    (let ((live (chat-ui-transcript-test--visible))
          (id (chat-session-id chat--current-session)))
      ;; Equality is only worth asserting if the live screen held the
      ;; steps in the first place.
      (should (string-match-p "Looking that up now" live))
      (should (string-match-p "The answer is 42" live))
      (chat-session-save chat--current-session)
      ;; A reopen is a fresh buffer over a session read back from disk,
      ;; not a redraw of the buffer that still holds the run's state.
      (with-temp-buffer
        (let ((reloaded (chat-session-load id)))
          (should reloaded)
          (setq-local chat--current-session reloaded)
          (chat-ui-setup-buffer reloaded)
          (should (equal (chat-ui-transcript-test--visible) live)))))))

;; ------------------------------------------------------------------
;; What folds and what does not
;; ------------------------------------------------------------------

(ert-deftest chat-ui-transcript-folds-tool-work-behind-a-row ()
  "Tool work starts folded: a summary row stands in for it."
  (chat-ui-transcript-test--with-run ()
    (let ((visible (chat-ui-transcript-test--visible)))
      (should (string-match-p "Tool work" visible))
      ;; The durable tool event and result are behind the row.  The model's
      ;; readable MDP plan remains ordinary assistant content.
      (should-not (string-match-p "echo:hi" visible))
      (should (string-match-p "demo_tool" visible)))))

(ert-deftest chat-ui-transcript-fold-row-carries-a-group-to-toggle ()
  "A fold row is identified, so a toggle has something to name."
  (chat-ui-transcript-test--with-run ()
    (should (chat-ui-transcript-test--fold-groups))))

(ert-deftest chat-ui-transcript-toggling-a-fold-reveals-what-it-hid ()
  "Folded is not lost: opening a row shows that step's tool work.

Each recorded message folds its own work, so the tool call and the result
that follows it sit behind separate rows: opening one reveals the call and
leaves the result folded until its own row is opened."
  (chat-ui-transcript-test--with-run ()
    (should-not (string-match-p "Tool call: demo_tool"
                                (chat-ui-transcript-test--visible)))
    (let ((group (car (chat-ui-transcript-test--fold-groups))))
      (setq chat-ui--opened-fold-groups (list group))
      (chat-ui--redraw-conversation t)
      (let ((visible (chat-ui-transcript-test--visible)))
        (should (string-match-p "Tool call: demo_tool" visible))
        (should-not (string-match-p "echo:hi" visible))))
    (setq chat-ui--opened-fold-groups (chat-ui-transcript-test--fold-groups))
    (chat-ui--redraw-conversation t)
    (should (string-match-p "echo:hi" (chat-ui-transcript-test--visible)))))

(ert-deftest chat-ui-transcript-toggle-command-works-from-the-row ()
  "`chat-ui-toggle-fold' opens the group under point and closes it again."
  (chat-ui-transcript-test--with-run ()
    (goto-char chat-ui--conversation-start)
    (should (text-property-search-forward 'chat-ui-fold-group))
    (goto-char (previous-single-property-change (point) 'chat-ui-fold-group))
    (chat-ui-toggle-fold)
    (should (string-match-p "Tool call: demo_tool"
                            (chat-ui-transcript-test--visible)))
    (goto-char chat-ui--conversation-start)
    (should (text-property-search-forward 'chat-ui-fold-group))
    (goto-char (previous-single-property-change (point) 'chat-ui-fold-group))
    (chat-ui-toggle-fold)
    (should-not (string-match-p "Tool call: demo_tool"
                                (chat-ui-transcript-test--visible)))))

(ert-deftest chat-ui-transcript-toggle-refuses-where-there-is-no-fold ()
  "Pressing the key on ordinary text says so rather than doing nothing."
  (chat-ui-transcript-test--with-run ()
    (goto-char chat-ui--conversation-start)
    (should (search-forward "The answer is 42." nil t))
    (should-error (chat-ui-toggle-fold) :type 'user-error)))

(ert-deftest chat-ui-transcript-toggle-all-folds-opens-then-closes ()
  "One command reaches the detail without hunting for a row."
  (chat-ui-transcript-test--with-run ()
    (chat-ui-toggle-all-folds)
    (should (string-match-p "echo:hi" (chat-ui-transcript-test--visible)))
    (chat-ui-toggle-all-folds)
    (should-not (string-match-p "echo:hi"
                                (chat-ui-transcript-test--visible)))))

(ert-deftest chat-ui-transcript-does-not-fold-the-answer ()
  "The answer is not a channel and is never hidden."
  (chat-ui-transcript-test--with-run ()
    (should (string-match-p "The answer is 42."
                            (chat-ui-transcript-test--visible)))
    (should-not (chat-transcript-channel
                 '(:category ai-final :work nil)))))

;; ------------------------------------------------------------------
;; Typography
;; ------------------------------------------------------------------

(ert-deftest chat-ui-transcript-renders-user-and-assistant-markdown-alike ()
  "A Markdown construct has one projection regardless of who wrote it."
  (with-temp-buffer
    (let ((source "**Current diagnosis**: continue"))
      (chat-ui--insert-part (list :category 'user :text source))
      (chat-ui--insert-part (list :category 'ai-final :text source))
      (let ((faces (chat-ui-transcript-test--faces-of-all
                    "Current diagnosis")))
        (should (= 2 (length faces)))
        (dolist (face faces)
          (should (memq 'bold face))))
      ;; Rendering is non-destructive: the shared source remains available
      ;; for copy, persistence, and marker toggling.
      (should (= 8 (cl-count ?* (buffer-string)))))))

(ert-deftest chat-ui-transcript-renders-mixed-artifacts-in-message-order ()
  "Text and compact attachment rows retain their exact message order."
  (let* ((image-id (make-string 64 ?a))
         (file-id (make-string 64 ?b))
         (parts
          (list
           (chat-content-text-part "before")
           (chat-content-part-create
            :type 'image :attachment-id image-id :name "plot.png"
            :mime-type "image/png" :size 8 :sha256 image-id)
           (chat-content-text-part "between")
           (chat-content-part-create
            :type 'file :attachment-id file-id :name "report.txt"
            :mime-type "text/plain" :size 6 :sha256 file-id)
           (chat-content-text-part "after"))))
    (with-temp-buffer
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) nil)))
        (chat-ui--insert-part
         (list :category 'ai-final :text "beforebetweenafter"
               :content-parts parts)))
      (let* ((visible (buffer-string))
             (before (string-match "before" visible))
             (image (string-match "\\[image\\] plot.png" visible))
             (between (string-match "between" visible))
             (file (string-match "\\[file\\] report.txt" visible))
             (after (string-match "after" visible)))
        (should (< before image between file after))
        (let ((label (string-match "Assistant:" visible)))
          (should label)
          (should-not (string-match "Assistant:" visible (1+ label))))
        (should-not (string-match-p chat-attachment-directory visible))
        (goto-char (1+ image))
        (should (eq (get-text-property (point) 'keymap)
                    chat-ui-attachment-map))
        (let ((attached (get-text-property (point) 'chat-ui-attachment))
              opened)
          (should (chat-content-part-p attached))
          (cl-letf (((symbol-function 'chat-ui--open-attachment-part)
                     (lambda (part) (setq opened part))))
            (chat-ui-open-attachment-at-point))
          (should (eq opened attached)))))))

(ert-deftest chat-ui-transcript-caches-verified-inline-images ()
  "A redraw reuses one verified decode for an unchanged image payload."
  (chat-test-with-temp-dir
   (let* ((chat-attachment-directory (expand-file-name "attachments/" temp-dir))
          (part (chat-content-attach-artifact
                 "image bytes" "plot.png" "image/png"
                 (chat-content-artifact-provenance-create
                  'assistant "session-cache" "run-cache")))
          (original-file (symbol-function 'chat-content-part-file))
          (file-reads 0)
          (decodes 0))
     (with-temp-buffer
       (setq-local chat-ui--attachment-image-cache nil)
       (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
                 ((symbol-function 'chat-content-part-file)
                  (lambda (value)
                    (setq file-reads (1+ file-reads))
                    (funcall original-file value)))
                 ((symbol-function 'create-image)
                  (lambda (&rest _)
                    (setq decodes (1+ decodes))
                    'verified-image)))
         (chat-ui--insert-attachment-part part)
         (chat-ui--insert-attachment-part part))
       (should (= 1 file-reads))
       (should (= 1 decodes))
       (goto-char (point-min))
       (should (eq 'verified-image (get-text-property (point) 'display)))))))

(ert-deftest chat-ui-transcript-artifacts-survive-session-reload ()
  "A saved mixed answer redraws identically from durable session state."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory (expand-file-name "sessions/" temp-dir))
          (chat-attachment-directory (expand-file-name "attachments/" temp-dir))
          (session (chat-session-create "Artifact Session" 'kimi))
          (artifact (chat-content-attach-artifact
                     "payload" "result.bin" "application/octet-stream"
                     (chat-content-artifact-provenance-create
                      'assistant (chat-session-id session) "run-reload")))
          (parts (list (chat-content-text-part "before") artifact
                       (chat-content-text-part "after"))))
     (chat-session-add-message
      session
      (make-chat-message
       :id "answer-with-file" :role :assistant :content "beforeafter"
       :content-parts parts :timestamp (current-time)))
     (let (live)
       (with-temp-buffer
         (setq-local chat--current-session session)
         (cl-letf (((symbol-function 'display-graphic-p)
                    (lambda (&optional _) nil)))
           (chat-ui-setup-buffer session))
         (setq live (chat-ui-transcript-test--visible)))
       (chat-session-save session)
       (with-temp-buffer
         (let ((reloaded (chat-session-load (chat-session-id session))))
           (should reloaded)
           (setq-local chat--current-session reloaded)
           (cl-letf (((symbol-function 'display-graphic-p)
                      (lambda (&optional _) nil)))
             (chat-ui-setup-buffer reloaded))
           (should (equal live (chat-ui-transcript-test--visible)))
           (should (string-match-p "\\[file\\] result.bin" live))))))))

(ert-deftest chat-ui-transcript-provider-artifact-completes-the-user-workflow ()
  "One UI request persists, redraws, reloads and opens a provider artifact."
  (chat-ui-transcript-test--with-run
      ((chat-attachment-directory
        (expand-file-name "attachments/" temp-dir))
       (responses
        (list
         (list
          :content "Artifact ready."
          :provider-parts
          (list
           (chat-content-provider-text-part "Artifact ready.")
           (chat-content-provider-artifact-part
            (base64-encode-string "generated payload" t)
            "generated.txt" "text/plain"))))))
    (let* ((answer
            (seq-find
             (lambda (message)
               (eq 'ai-final (chat-transcript-category message)))
             (reverse (chat-session-messages session))))
           (parts (and answer (chat-message-content-parts answer)))
           (artifact (cadr parts))
           (visible (chat-ui-transcript-test--visible)))
      (should answer)
      (should (equal '(text file)
                     (mapcar #'chat-content-part-type parts)))
      (should (equal "generated payload"
                     (with-temp-buffer
                       (insert-file-contents-literally
                        (chat-content-part-file artifact))
                       (buffer-string))))
      (should (string-match-p "Artifact ready\\." visible))
      (should (string-match-p "\\[file\\] generated\\.txt" visible))
      (should-not (string-match-p chat-attachment-directory visible))
      (goto-char chat-ui--conversation-start)
      (should (search-forward "[file] generated.txt" chat-ui--messages-end t))
      (let (opened)
        (cl-letf (((symbol-function 'chat-ui--open-attachment-part)
                   (lambda (part) (setq opened part))))
          (chat-ui-open-attachment-at-point))
        (should (eq artifact opened)))
      (let ((before-reload visible))
        (chat-session-save session)
        (let ((reloaded (chat-session-load (chat-session-id session))))
          (should reloaded)
          (setq-local chat--current-session reloaded)
          (chat-ui-setup-buffer reloaded)
          (should (equal before-reload
                         (chat-ui-transcript-test--visible))))))))

(ert-deftest chat-ui-transcript-live-answer-has-a-transient-identity ()
  "Partial stream text cannot look like committed assistant history."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "Live identity" 'kimi)))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (setq chat-ui--live-response-content "Still arriving")
       (chat-ui--render-live-region)
       (goto-char chat-ui--conversation-start)
       (should (search-forward "Assistant (live):" chat-ui--messages-end t))
       (should (eq (get-text-property (match-beginning 0) 'chat-ui-role)
                   'assistant-live))
       (should-not
        (seq-find (lambda (message)
                    (eq (chat-transcript-category message) 'ai-final))
                  (chat-session-messages session)))
       (chat-session-add-message
        session
        (chat-transcript-stamp
         (make-chat-message :id "assistant-1" :role :assistant
                            :content "Committed answer"
                            :timestamp (current-time))
         :category 'ai-final))
       (setq chat-ui--live-response-content "")
       (chat-ui--redraw-conversation)
       (goto-char chat-ui--conversation-start)
       (should (search-forward "Assistant:" chat-ui--messages-end t))
       (should-not (search-forward "Assistant (live):"
                                   chat-ui--messages-end t))))))

(ert-deftest chat-ui-transcript-interim-prose-is-italic ()
  "Prose on the way to the answer is meant to be read, not mistaken for it."
  (chat-ui-transcript-test--with-run ()
    (should (eq (chat-ui-transcript-test--face-of "Looking that up now")
                'chat-transcript-interim))
    (should (eq (face-attribute 'chat-transcript-interim :slant nil t)
                'italic))))

(ert-deftest chat-ui-transcript-separates-the-answer-from-the-detail ()
  "Detail lines run together as one block, so the answer needs air.

Without it the answer's header reads as one more detail line."
  (chat-ui-transcript-test--with-run ()
    (should (string-match-p "\n\nAssistant:"
                            (chat-ui-transcript-test--visible)))))

(ert-deftest chat-ui-transcript-detail-lines-stay-one-block ()
  "Consecutive detail is not broken up by blank lines."
  (chat-ui-transcript-test--with-run ()
    (chat-ui-toggle-all-folds)
    (should
     (string-match-p
      (concat "Tool result\n"
              "    Evidence ID: [^\n]+\n"
              "    echo:hi")
      (chat-ui-transcript-test--visible)))))

(ert-deftest chat-ui-transcript-renders-mdp-tool-results-as-documents ()
  "Expanded structured results use the shared Markdown document renderer."
  (with-temp-buffer
    (chat-ui--insert-part
     '(:category ai-progress :work tool-result
       :content-format mdp
       :text "- status: opened\n- path: demo.el"))
    (goto-char (point-min))
    (should (search-forward "- status" nil t))
    (should (equal "•"
                   (get-text-property (match-beginning 0) 'display)))
    (should (search-forward "- path" nil t))))

(ert-deftest chat-ui-transcript-the-answer-is-ordinary-text ()
  "The answer carries no detail face of its own."
  (chat-ui-transcript-test--with-run ()
    (let ((face (chat-ui-transcript-test--face-of "The answer is 42.")))
      (should-not (memq face '(chat-transcript-interim
                               chat-transcript-thinking
                               chat-transcript-tool-call
                               chat-transcript-tool-result
                               chat-transcript-fold-row))))))

(ert-deftest chat-ui-transcript-thinking-is-dim-and-folded-by-default ()
  "Reasoning is detail: dim, and behind a row until asked for."
  (should (eq (chat-transcript-fold-style 'thinking) 'collapsed))
  (should (eq (chat-transcript-fold-style 'tool-work) 'collapsed))
  (should (eq (chat-transcript-fold-style 'interim) 'expanded))
  (should (eq (chat-transcript-part-face '(:category ai-progress
                                           :work thinking))
              'chat-transcript-thinking)))

(ert-deftest chat-ui-transcript-reasoning-reaches-the-screen ()
  "Reasoning rides on the step that produced it, so it has to be drawn.

It lives in metadata rather than in a message of its own, which is what
keeps it out of a request; a display that only walked messages would
never show it at all."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "Reasoning Session" 'kimi))
          (message (make-chat-message :id "a-1" :role :assistant
                                      :content "Answer."
                                      :timestamp (current-time))))
     (chat-transcript-set-reasoning message "Weighing two options.")
     (chat-session-add-message session message)
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       ;; Folded by default, so the row is what shows.
       (should (string-match-p "Thinking" (chat-ui-transcript-test--visible)))
       (chat-ui-toggle-all-folds)
       (should (string-match-p "Weighing two options"
                               (chat-ui-transcript-test--visible)))))))

;; ------------------------------------------------------------------
;; The live tail
;; ------------------------------------------------------------------

(ert-deftest chat-ui-transcript-streaming-appends-only-the-delta ()
  "A reply arrives in many chunks; redrawing all of it each time is
quadratic, so the tail appends when the new text extends the old."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "Stream Session" 'kimi)))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (chat-ui--render-response-state (current-buffer) chat-ui--live-start
                                       "Hello" nil)
       (let ((body (plist-get chat-ui--last-render :body-start)))
         (should body)
         (chat-ui--render-response-state (current-buffer) chat-ui--live-start
                                         "Hello there" nil)
         ;; Same body position means the text above it was not rewritten.
         (should (= (plist-get chat-ui--last-render :body-start) body)))
       (should (string-match-p "Hello there"
                               (chat-ui-transcript-test--visible)))))))

(ert-deftest chat-ui-transcript-live-tail-does-not-eat-committed-steps ()
  "The tail is bounded below by the record, so it cannot overwrite it."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "Bound Session" 'kimi)))
     (chat-session-add-message
      session
      (make-chat-message :id "user-1" :role :user :content "First question"
                         :timestamp (current-time)))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (chat-ui--render-response-state (current-buffer) chat-ui--live-start
                                       "partial reply" nil)
       (let ((visible (chat-ui-transcript-test--visible)))
         (should (string-match-p "First question" visible))
         (should (string-match-p "partial reply" visible)))))))

(ert-deftest chat-ui-transcript-a-recorded-step-leaves-the-tail ()
  "Once a step is on the record the tail starts over, so the next chunk
cannot reach back over it."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "Handoff Session" 'kimi)))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (chat-ui--render-response-state (current-buffer) chat-ui--live-start
                                       "step one text" nil)
       (let ((tail-before (marker-position chat-ui--live-start)))
         (chat-session-add-message
          session
          (make-chat-message :id "a-1" :role :assistant
                             :content "step one text"
                             :timestamp (current-time)))
         (setq chat-ui--live-response-content "")
         (chat-ui--redraw-conversation)
         (should (> (marker-position chat-ui--live-start) tail-before))
         (chat-ui--render-response-state (current-buffer) chat-ui--live-start
                                         "step two text" nil)
         (let ((visible (chat-ui-transcript-test--visible)))
           (should (string-match-p "step one text" visible))
           (should (string-match-p "step two text" visible))))))))

;; ------------------------------------------------------------------
;; Drawing a reply
;; ------------------------------------------------------------------

(defun chat-ui-transcript-test--fenced (blocks)
  "Return BLOCKS paragraphs, each followed by a fenced code block."
  (mapconcat (lambda (index)
               (format "Paragraph %d.\n\n```elisp\n(marker %d)\n```\n\n"
                       index index))
             (number-sequence 1 blocks) ""))

(defun chat-ui-transcript-test--draw-cost (blocks)
  "Return bytes allocated drawing a reply of BLOCKS blocks."
  (cl-flet ((allocated ()
              (let ((counts (memory-use-counts)))
                (+ (* 16 (nth 0 counts)) (* 8 (nth 2 counts)) (nth 4 counts)))))
    (let ((content (chat-ui-transcript-test--fenced blocks)))
      (with-temp-buffer
        (let ((before (allocated)))
          (chat-ui--insert-formatted-response content)
          (- (allocated) before))))))

(ert-deftest chat-ui-transcript-drawing-a-reply-is-linear-in-its-length ()
  "Drawing searched a fresh copy of the text that remained, per block.

Two copies per block, so a reply cost its length times its number of
blocks: 320KB of prose and code allocated 986MB and took 592ms, ten times
a collection threshold to draw one reply once.  Nothing about that is
visible at the size of a test, so what is asserted is the shape: four
times the text may not cost sixteen times as much."
  (let ((small (chat-ui-transcript-test--draw-cost 200))
        (large (chat-ui-transcript-test--draw-cost 800)))
    (should (> small 0))
    (should (< large (* 8 small)))))

(ert-deftest chat-ui-transcript-a-drawn-reply-keeps-its-blocks-and-prose ()
  "Faces on the blocks, and everything between them still there."
  (with-temp-buffer
    (chat-ui--insert-formatted-response
     "Before.\n\n```elisp\n(one)\n```\n\nBetween.\n\n```\n(two)\n```\n\nAfter.")
    (let ((text (buffer-string)))
      (dolist (part '("Before." "(one)" "Between." "(two)" "After."))
        (should (string-match-p (regexp-quote part) text))))
    (goto-char (point-min))
    (should (search-forward "(one)" nil t))
    ;; A language names the block, so it is drawn as code.
    (should (eq (get-text-property (match-beginning 0) 'face)
                'chat-code-block-face))))

(ert-deftest chat-ui-transcript-an-unclosed-block-is-drawn-as-it-arrived ()
  "The half-arrived block of a reply still streaming."
  (with-temp-buffer
    (chat-ui--insert-formatted-response "Text.\n\n```elisp\n(unfinished")
    (should (equal (buffer-string) "Text.\n\n```elisp\n(unfinished"))))

(ert-deftest chat-ui-transcript-a-batched-update-can-carry-whole-code-blocks ()
  "The stream now publishes in fewer, larger steps as a reply grows.

Accumulating a reply cost 165 times its own size when every piece was
handed over, so the agent hands over less often once the reply is long --
which means one update now carries what a dozen used to.  With small
pieces a fence spanned several updates and only the last one closed it;
with a large one a single update opens and closes many.  The append
resumes from a fence-safe point in the *old* text, so all of the new text
has to be drawn however much of it arrives at once."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "Batched Session" 'kimi))
          (reply (mapconcat
                  (lambda (index)
                    (format "Paragraph %d.\n\n```elisp\n(marker %d)\n```\n\n"
                            index index))
                  (number-sequence 1 40) "")))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       ;; Handed over the way the accumulator hands it over: every update
       ;; is the whole reply so far, and the steps grow with it.
       (let ((published 0))
         (while (< published (length reply))
           (setq published (min (length reply)
                                (+ published (max 200 (/ published 8)))))
           (chat-ui--render-response-state (current-buffer)
                                           chat-ui--live-start
                                           (substring reply 0 published)
                                           nil)))
       (let ((visible (chat-ui-transcript-test--visible)))
         (dolist (index '(1 2 20 39 40))
           (should (string-match-p (format "Paragraph %d\\." index) visible))
           (should (string-match-p (format "(marker %d)" index) visible))))))))

;; ------------------------------------------------------------------
;; Where the cursor is left
;; ------------------------------------------------------------------

(ert-deftest chat-ui-transcript-a-redraw-does-not-throw-point-to-the-top ()
  "Reported from a long reply: the cursor jumped to the conversation's
first line the moment a step was recorded.

Following the output leaves point at the end of the live tail, which is
inside the region a redraw deletes. The marker `save-excursion' keeps
collapses to the start of the deletion, and re-insertion leaves it there,
so the cursor came back at the top of everything that had just been
drawn."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "Point Session" 'kimi)))
     (chat-session-add-message
      session
      (make-chat-message :id "u-1" :role :user :content "A question"
                         :timestamp (current-time)))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (chat-ui--render-response-state (current-buffer) chat-ui--live-start
                                       "a reply being streamed" nil)
       ;; Where following the output puts it.
       (goto-char chat-ui--messages-end)
       (chat-session-add-message
        session
        (make-chat-message :id "a-1" :role :assistant
                           :content "a reply being streamed"
                           :timestamp (current-time)))
       (setq chat-ui--live-response-content "")
       (chat-ui--redraw-conversation)
       (should (= (point) (marker-position chat-ui--messages-end)))
       (should (> (point) (marker-position chat-ui--conversation-start)))))))

(ert-deftest chat-ui-transcript-a-redraw-leaves-a-typing-cursor-alone ()
  "Point outside the redrawn region stays exactly where it was, which is
the reason the region is bounded in the first place."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "Typing Session" 'kimi)))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (goto-char (point-max))
       (chat-session-add-message
        session
        (make-chat-message :id "u-1" :role :user :content "Typed while busy"
                           :timestamp (current-time)))
       (chat-ui--redraw-conversation)
       ;; The conversation above grew, so the input moved; the cursor
       ;; moved with it rather than being left behind in the transcript.
       (should (= (point) (point-max)))))))

(ert-deftest chat-ui-transcript-appends-a-recorded-message-without-rewriting-history ()
  "A recorded message joins the display without mutating older text."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "Stable append" 'kimi))
          (first (make-chat-message
                  :id "stable-u-1" :role :user :content "Read this first"
                  :timestamp (current-time))))
     (chat-session-add-message session first)
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (let* ((old-end (marker-position chat-ui--live-start))
              (snapshot (buffer-substring
                         (marker-position chat-ui--conversation-start)
                         old-end)))
         (goto-char (marker-position chat-ui--conversation-start))
         (search-forward "Read this first" old-end)
         (let ((reader-point (point)))
           (chat-session-add-message
            session
            (make-chat-message
             :id "stable-a-1" :role :assistant :content "Appended answer"
             :timestamp (current-time)))
           (chat-ui--redraw-conversation)
           (should (= reader-point (point)))
           (should (equal snapshot
                          (buffer-substring
                           (marker-position chat-ui--conversation-start)
                           old-end)))
           (goto-char old-end)
           (search-forward "Appended answer" chat-ui--live-start)
           (should (equal (get-text-property (1- (point))
                                            'chat-ui-message-id)
                          "stable-a-1"))))))))

(ert-deftest chat-ui-transcript-survives-one-thousand-live-redraws ()
  "Live output preserves committed text, properties, point and prompt."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "Stable stress" 'kimi)))
     (chat-session-add-message
      session
      (make-chat-message
       :id "stable-u" :role :user :content "Historical question"
       :timestamp (current-time)))
     (chat-session-add-message
      session
      (make-chat-message
       :id "stable-a" :role :assistant :content "Historical answer"
       :timestamp (current-time)))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (goto-char (point-max))
       (insert "draft remains")
       (let* ((committed-end (marker-position chat-ui--live-start))
              (snapshot
               (buffer-substring
                (marker-position chat-ui--conversation-start) committed-end)))
         (goto-char (marker-position chat-ui--conversation-start))
         (search-forward "Historical question" committed-end)
         (let ((reader-point (point)))
           (dotimes (index 1000)
             (setq chat-ui--live-response-content
                   (format "## Live update\n\nchunk %d" index))
             (chat-ui--render-live-region))
           (should (= reader-point (point)))
           (should (equal snapshot
                          (buffer-substring
                           (marker-position chat-ui--conversation-start)
                           committed-end)))
           (should (equal (chat-ui--input-text) "draft remains"))
           (should (chat-ui--input-prompt-bounds))
           (goto-char (marker-position chat-ui--conversation-start))
           (search-forward "Historical answer" committed-end)
           (should (eq (get-text-property (1- (point))
                                         'chat-ui-committed-message)
                       t))))))))

(ert-deftest chat-ui-transcript-permits-explicit-fold-redraw ()
  "A reader can still change a fold despite automatic redraw immutability."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "Stable fold" 'kimi))
          (message
           (make-chat-message
            :id "stable-tool" :role :assistant :content "working"
            :timestamp (current-time))))
     (chat-transcript-stamp message :turn 1 :step 1
                            :category 'ai-progress :work 'thinking)
     (chat-session-add-message session message)
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (goto-char (marker-position chat-ui--conversation-start))
       (should (get-text-property (point) 'chat-ui-fold-group))
       (chat-ui-toggle-fold)
       (should (string-match-p "working" (buffer-string)))))))

(ert-deftest chat-ui-transcript-rebuilds-after-a-non-append-record-change ()
  "A replaced durable prefix is drawn again instead of left stale.

The append path can only add; when the record itself changed shape the
transcript is rebuilt from the record, because showing text the session no
longer holds is worse than moving a reading position in the rare case that
the record was edited or truncated."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "Record change" 'kimi))
          (first
           (make-chat-message
            :id "original" :role :user :content "Original text"
            :timestamp (current-time)))
          emitted)
     (chat-session-add-message session first)
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (setf (chat-session-messages session)
             (list
              (make-chat-message
               :id "replacement" :role :user
               :content "Replacement text" :timestamp (current-time))))
       (cl-letf (((symbol-function 'chat-event-emit)
                  (lambda (type &rest arguments)
                    (setq emitted (cons type arguments)))))
         (chat-ui--redraw-conversation))
       (should (string-match-p "Replacement text" (buffer-string)))
       (should-not (string-match-p "Original text" (buffer-string)))
       (should (eq (car emitted) 'presentation-invariant-repaired))
       (should
        (equal
         (alist-get 'repair (plist-get (cdr emitted) :payload))
         "rebuilt-from-record"))))))

(ert-deftest chat-ui-transcript-an-automatic-redraw-renders-only-new-messages ()
  "An append costs one message of rendering, not the whole transcript.

Re-rendering every committed message on every recorded step is what makes a
long conversation pay its own length again for each tool result, so the
automatic path must not touch what is already drawn."
  (chat-test-with-temp-dir
   (let ((session (chat-session-create "Append cost" 'kimi)))
     (dotimes (index 30)
       (chat-session-add-message
        session
        (make-chat-message :id (format "m-%d" index) :role :assistant
                           :content (format "message %d" index)
                           :timestamp (current-time))))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (chat-session-add-message
        session
        (make-chat-message :id "m-new" :role :assistant
                           :content "the newly recorded step"
                           :timestamp (current-time)))
       (let* ((original (symbol-function 'chat-ui--insert-message))
              (rendered nil))
         (cl-letf (((symbol-function 'chat-ui--insert-message)
                    (lambda (message)
                      (push (chat-message-id message) rendered)
                      (funcall original message))))
           (chat-ui--redraw-conversation))
         (should (equal rendered '("m-new"))))))))

(ert-deftest chat-ui-transcript-preserves-one-thousand-message-boundaries ()
  "A long stable transcript retains every role and message boundary."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-session-auto-save nil)
          (session (chat-session-create "Stable boundaries" 'kimi)))
     (chat-session-add-message
      session
      (chat-transcript-stamp
       (make-chat-message
        :id "stable-anchor" :role :user :content "Reader anchor"
        :timestamp (current-time))
       :turn 1 :step 0 :category 'user))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (goto-char (marker-position chat-ui--input-overlay))
       (insert "boundary draft")
       (goto-char (marker-position chat-ui--conversation-start))
       (search-forward "Reader anchor")
       (let ((reader-point (point)))
         (dotimes (index 1000)
           (let* ((kind (% index 3))
                  (message
                   (make-chat-message
                    :id (format "stable-boundary-%d" index)
                    :role (if (= kind 0) :user :assistant)
                    :content (format "Boundary message %d" index)
                    :timestamp (current-time))))
             (chat-transcript-stamp
              message :turn (+ index 2) :step (if (= kind 0) 0 1)
              :category (pcase kind
                          (0 'user)
                          (1 'ai-final)
                          (_ 'ai-progress))
              :work (and (= kind 2) 'thinking))
             (chat-session-add-message session message)
             (chat-ui--redraw-conversation)))
         (should (= reader-point (point)))
         (should (equal (chat-ui--input-text) "boundary draft"))
         (should (chat-ui--input-prompt-bounds))
         (let ((position (marker-position chat-ui--conversation-start))
               (end (marker-position chat-ui--live-start))
               message-ids
               user-face
               assistant-face)
           (while (< position end)
             (when-let ((id (get-text-property
                             position 'chat-ui-message-id)))
               (push id message-ids))
             (pcase (get-text-property position 'face)
               ('chat-ui-role-user (setq user-face t))
               ('chat-ui-role-assistant (setq assistant-face t)))
             (setq position
                   (or (next-property-change position nil end) end)))
           (should (= (length (delete-dups message-ids)) 1001))
           (should user-face)
           (should assistant-face)))))))

(defun chat-ui-transcript-test--reader-state (lines)
  "Return a captured window state for a reader parked LINES into history.

Built by hand: a batch frame has no real display, so `window-end' cannot say
whether a window was following, and the restore path is exactly what is under
test here."
  (goto-char chat-ui--conversation-start)
  (forward-line lines)
  (let ((start (point)))
    (list (list :window (selected-window)
                :follow nil
                :input-point nil
                :point (copy-marker start t)
                :start (copy-marker start t)
                :point-live-offset nil
                :start-live-offset nil
                :start-anchor (chat-ui--message-anchor start)))))

(ert-deftest chat-ui-transcript-a-reader-anchor-names-the-message-and-line ()
  "A reader's place is named by message and line, not by a bare marker.

Only a rebuild deletes committed text.  A marker inside the deleted region
collapses to its beginning, so the reader who was twelve lines into the
transcript came back at the top; naming the message and the line survives the
rewrite.  (Whether the window visibly stays put is what the graphical gate in
`tests/live/' measures; a batch frame has no display to measure.)"
  (chat-test-with-temp-dir
   (let ((session (chat-session-create "Rebuild reader" 'kimi)))
     (dotimes (index 30)
       (chat-session-add-message
        session
        (make-chat-message :id (format "m-%d" index)
                           :role (if (zerop (% index 2)) :user :assistant)
                           :content (format "message %d" index)
                           :timestamp (current-time))))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (goto-char chat-ui--conversation-start)
       (forward-line 12)
       (let* ((anchor (chat-ui--message-anchor (point)))
              (expected (point)))
         (should anchor)
         (should (equal "m-12" (car anchor)))
         (should (= 0 (cdr anchor)))
         (chat-ui--redraw-conversation t)
         (should (= expected (chat-ui--message-anchor-position anchor)))
         ;; A position that is not inside a drawn message has no anchor, so
         ;; the input area and the tail never invent one.
         (should-not (chat-ui--message-anchor chat-ui--live-start)))))))

(ert-deftest chat-ui-transcript-toggling-a-fold-leaves-the-reader-on-the-row ()
  "Folding a row does not move point off the row being folded."
  (chat-ui-transcript-test--with-run ()
    (goto-char chat-ui--conversation-start)
    (should (text-property-search-forward 'chat-ui-fold-group))
    (goto-char (previous-single-property-change (point) 'chat-ui-fold-group))
    (let ((group (get-text-property (point) 'chat-ui-fold-group)))
      (chat-ui-toggle-fold)
      (should (equal group (get-text-property (point) 'chat-ui-fold-group))))))

(provide 'test-chat-ui-transcript)
;;; test-chat-ui-transcript.el ends here
