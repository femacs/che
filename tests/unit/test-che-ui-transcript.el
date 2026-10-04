;;; test-che-ui-transcript.el --- Transcript rendering and folding -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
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
(require 'che-ui)
(require 'che-transcript)

(defun che-ui-transcript-test--register-tool ()
  "Register the tool the stubbed run calls."
  (che-test-register-tool
   (make-che-forged-tool
    :id 'demo_tool
    :name "Demo Tool"
    :description "Echo one argument"
    :language 'elisp
    :parameters '((:name "input" :type "string" :required t))
    :compiled-function (lambda (input) (format "echo:%s" input))
    :is-active t
    :usage-count 0)))

(defmacro che-ui-transcript-test--with-run (bindings &rest body)
  "Run a two-step agent turn, then evaluate BODY in the chat buffer.

BINDINGS may set `responses' to override what the stub provider returns.
The default is a first step that calls a tool while also saying something,
and a second step that answers."
  (declare (indent 1))
  `(che-test-with-temp-dir
    (let* ((che-session-directory temp-dir)
           (che-tool-forge--registry (make-hash-table :test 'eq))
           (session (che-session-create "Transcript Session" 'kimi))
           (responses
            (list
             '(:content "Looking that up now.\n\n- tool_call:\n  - name: demo_tool\n  - arguments:\n    - input: hi")
             '(:content "The answer is 42.")))
           ,@bindings)
      (che-ui-transcript-test--register-tool)
      (che-session-add-message
       session
       (che-transcript-stamp
        (make-che-message :id "user-1" :role :user
                           :content "Use a tool"
                           :timestamp (current-time))
        :turn 1 :step 0 :category 'user))
      ;; Initial input must be committed before the UI freezes its turn.
      (che-test-store-wait (lambda () (che-session-messages session)))
      (with-temp-buffer
        (setq-local che--current-session session)
        (che-ui-setup-buffer session)
        (cl-letf (((symbol-function 'che-llm-request-async)
                   (lambda (_model _messages success _error _options)
                     (funcall success (pop responses))
                     'request-handle)))
          (che-ui--get-response-sync)
          ;; Keep transport stubs and the owning UI buffer alive through all
          ;; native ACK callbacks. Only this batch harness pumps the loop.
          (che-test-store-wait
           (lambda ()
             (and (null responses)
                  (null che-ui--active-agent-run)
                  (zerop (che-session-store-pending
                          (che-session-storage session)))))))
        ,@body))))

(defun che-ui-transcript-test--save-and-close (session root)
  "Await SESSION's committed save and close only fixture workers in ROOT."
  (let ((handle (che-session-save-async session)))
    (should handle)
    (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
    (should (che-session-store-handle-committed-p handle)))
  (che-test-close-owned-session-writers (list root)))

(ert-deftest che-ui-transcript-terminal-marker-waits-for-native-ack ()
  "Terminal rows join the native ordered writer and appear only after ACK."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "terminal" 'kimi))
          (marker (make-che-message :id "terminal-test" :role :system
                                    :content "Done" :timestamp (current-time))))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (let ((handle (che-ui--record-terminal-marker marker session)))
         (should-not (che-session-messages session))
         (should-not che-ui--last-outcome)
         (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
         (should (che-session-store-handle-committed-p handle))
         (should (equal "Done" che-ui--last-outcome))
         (should (= 1 (length (che-session-messages session)))))))))

(ert-deftest che-ui-transcript-terminal-ack-respects-buffer-and-successor ()
  "A late terminal ACK neither switches Sessions nor owns a successor status."
  (let ((session (make-che-session :id "old"))
        (other (make-che-session :id "other"))
        (marker (make-che-message :id "end" :content "old outcome"))
        continuation rendered)
    (with-temp-buffer
      (setq-local che--current-session session)
      (setq-local che-ui--last-outcome "successor")
      (cl-letf (((symbol-function 'che-session-append-messages-async)
                 (lambda (_session _messages callback &rest _)
                   (setq continuation callback) 'owned-handle))
                ((symbol-function 'che-ui--response-active-p) (lambda () t))
                ((symbol-function 'che-ui--render-status-line)
                 (lambda () (ert-fail "Old ACK replaced successor status")))
                ((symbol-function 'che-ui--redraw-conversation)
                 (lambda (&rest _) (setq rendered t))))
        (should (eq 'owned-handle (che-ui--record-terminal-marker marker session)))
        (should-not rendered)
        (funcall continuation)
        (should rendered)
        (should (equal "successor" che-ui--last-outcome))
        (setq rendered nil che--current-session other)
        (funcall continuation)
        (should-not rendered)))))

(defun che-ui-transcript-test--visible ()
  "Return the conversation area as a string."
  (buffer-substring-no-properties che-ui--conversation-start
                                  che-ui--messages-end))

(defun che-ui-transcript-test--count (needle)
  "Return how many times NEEDLE appears in the conversation area."
  (let ((text (che-ui-transcript-test--visible))
        (start 0)
        (count 0))
    (while (string-match (regexp-quote needle) text start)
      (setq count (1+ count)
            start (match-end 0)))
    count))

(defun che-ui-transcript-test--fold-groups ()
  "Return the fold group keys on screen, in order."
  (let ((position che-ui--conversation-start)
        groups)
    (while (and position (< position che-ui--messages-end))
      (when-let ((group (get-text-property position 'che-ui-fold-group)))
        (unless (member group groups)
          (push group groups)))
      (setq position (next-single-property-change
                      position 'che-ui-fold-group nil che-ui--messages-end)))
    (nreverse groups)))

(defun che-ui-transcript-test--face-of (needle)
  "Return the face covering the first occurrence of NEEDLE."
  (save-excursion
    (goto-char che-ui--conversation-start)
    (when (search-forward needle che-ui--messages-end t)
      (get-text-property (match-beginning 0) 'face))))

(defun che-ui-transcript-test--faces-of-all (needle)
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

(ert-deftest che-ui-transcript-keeps-an-intermediate-step-on-screen ()
  "The prose of a step survives the step that follows it.

This is the whole complaint: the question stayed at the top, the answer
arrived at the bottom, and everything the run did in between was gone."
  (che-ui-transcript-test--with-run ()
    (let ((visible (che-ui-transcript-test--visible)))
      (should (string-match-p "Use a tool" visible))
      (should (string-match-p "Looking that up now" visible))
      (should (string-match-p "The answer is 42" visible)))))

(ert-deftest che-ui-transcript-never-shows-hidden-json-tool-syntax ()
  "The current transcript contains no obsolete JSON text-call syntax."
  (che-ui-transcript-test--with-run ()
    (should-not (string-match-p "function_call"
                                (che-ui-transcript-test--visible)))))

(ert-deftest che-ui-transcript-draws-the-answer-once ()
  "The answer is recorded and also arrives as the finished response.

Drawing both would show it twice."
  (che-ui-transcript-test--with-run ()
    (should (= (che-ui-transcript-test--count "The answer is 42.") 1))))

(ert-deftest che-ui-transcript-survives-being-reopened ()
  "Reopening a session shows what the run showed.

The screen is drawn from the record, so a reload cannot show less than
the live run did -- which it did when the live run kept its steps in a
buffer region and the record was never read back."
  (che-ui-transcript-test--with-run ()
    (let ((live (che-ui-transcript-test--visible))
          (id (che-session-id che--current-session)))
      ;; Equality is only worth asserting if the live screen held the
      ;; steps in the first place.
      (should (string-match-p "Looking that up now" live))
      (should (string-match-p "The answer is 42" live))
      (che-ui-transcript-test--save-and-close che--current-session temp-dir)
      ;; A reopen is a fresh buffer over a session read back from disk,
      ;; not a redraw of the buffer that still holds the run's state.
      (with-temp-buffer
        (let ((reloaded (che-session-load id)))
          (should reloaded)
          (setq-local che--current-session reloaded)
          (che-ui-setup-buffer reloaded)
          (should (equal (che-ui-transcript-test--visible) live)))))))

;; ------------------------------------------------------------------
;; What folds and what does not
;; ------------------------------------------------------------------

(ert-deftest che-ui-transcript-folds-tool-work-behind-a-row ()
  "Tool work starts folded: a summary row stands in for it."
  (che-ui-transcript-test--with-run ()
    (let ((visible (che-ui-transcript-test--visible)))
      (should (string-match-p "Tool work" visible))
      ;; The durable tool event and result are behind the row.  The model's
      ;; readable MDP plan remains ordinary assistant content.
      (should-not (string-match-p "echo:hi" visible))
      (should (string-match-p "demo_tool" visible)))))

(ert-deftest che-ui-transcript-fold-row-carries-a-group-to-toggle ()
  "A fold row is identified, so a toggle has something to name."
  (che-ui-transcript-test--with-run ()
    (should (che-ui-transcript-test--fold-groups))))

(ert-deftest che-ui-transcript-toggling-a-fold-reveals-what-it-hid ()
  "Folded is not lost: opening a row shows that step's tool work.

Each recorded message folds its own work, so the tool call and the result
that follows it sit behind separate rows: opening one reveals the call and
leaves the result folded until its own row is opened."
  (che-ui-transcript-test--with-run ()
    (should-not (string-match-p "Tool call: demo_tool"
                                (che-ui-transcript-test--visible)))
    (let ((group (car (che-ui-transcript-test--fold-groups))))
      (setq che-ui--opened-fold-groups (list group))
      (che-ui--redraw-conversation t)
      (let ((visible (che-ui-transcript-test--visible)))
        (should (string-match-p "Tool call: demo_tool" visible))
        (should-not (string-match-p "echo:hi" visible))))
    (setq che-ui--opened-fold-groups (che-ui-transcript-test--fold-groups))
    (che-ui--redraw-conversation t)
    (should (string-match-p "echo:hi" (che-ui-transcript-test--visible)))))

(ert-deftest che-ui-transcript-toggle-command-works-from-the-row ()
  "`che-ui-toggle-fold' opens the group under point and closes it again."
  (che-ui-transcript-test--with-run ()
    (goto-char che-ui--conversation-start)
    (should (text-property-search-forward 'che-ui-fold-group))
    (goto-char (previous-single-property-change (point) 'che-ui-fold-group))
    (che-ui-toggle-fold)
    (should (string-match-p "Tool call: demo_tool"
                            (che-ui-transcript-test--visible)))
    (goto-char che-ui--conversation-start)
    (should (text-property-search-forward 'che-ui-fold-group))
    (goto-char (previous-single-property-change (point) 'che-ui-fold-group))
    (che-ui-toggle-fold)
    (should-not (string-match-p "Tool call: demo_tool"
                                (che-ui-transcript-test--visible)))))

(ert-deftest che-ui-transcript-toggle-refuses-where-there-is-no-fold ()
  "Pressing the key on ordinary text says so rather than doing nothing."
  (che-ui-transcript-test--with-run ()
    (goto-char che-ui--conversation-start)
    (should (search-forward "The answer is 42." nil t))
    (should-error (che-ui-toggle-fold) :type 'user-error)))

(ert-deftest che-ui-transcript-toggle-all-folds-opens-then-closes ()
  "One command reaches the detail without hunting for a row."
  (che-ui-transcript-test--with-run ()
    (che-ui-toggle-all-folds)
    (should (string-match-p "echo:hi" (che-ui-transcript-test--visible)))
    (che-ui-toggle-all-folds)
    (should-not (string-match-p "echo:hi"
                                (che-ui-transcript-test--visible)))))

(ert-deftest che-ui-transcript-does-not-fold-the-answer ()
  "The answer is not a channel and is never hidden."
  (che-ui-transcript-test--with-run ()
    (should (string-match-p "The answer is 42."
                            (che-ui-transcript-test--visible)))
    (should-not (che-transcript-channel
                 '(:category ai-final :work nil)))))

;; ------------------------------------------------------------------
;; Typography
;; ------------------------------------------------------------------

(ert-deftest che-ui-transcript-renders-user-and-assistant-markdown-alike ()
  "A Markdown construct has one projection regardless of who wrote it."
  (with-temp-buffer
    (let ((source "**Current diagnosis**: continue"))
      (che-ui--insert-part (list :category 'user :text source))
      (che-ui--insert-part (list :category 'ai-final :text source))
      (let ((faces (che-ui-transcript-test--faces-of-all
                    "Current diagnosis")))
        (should (= 2 (length faces)))
        (dolist (face faces)
          (should (memq 'bold face))))
      ;; Rendering is non-destructive: the shared source remains available
      ;; for copy, persistence, and marker toggling.
      (should (= 8 (cl-count ?* (buffer-string)))))))

(ert-deftest che-ui-transcript-renders-mixed-artifacts-in-message-order ()
  "Text and compact attachment rows retain their exact message order."
  (let* ((image-id (make-string 64 ?a))
         (file-id (make-string 64 ?b))
         (parts
          (list
           (che-content-text-part "before")
           (che-content-part-create
            :type 'image :attachment-id image-id :name "plot.png"
            :mime-type "image/png" :size 8 :sha256 image-id)
           (che-content-text-part "between")
           (che-content-part-create
            :type 'file :attachment-id file-id :name "report.txt"
            :mime-type "text/plain" :size 6 :sha256 file-id)
           (che-content-text-part "after"))))
    (with-temp-buffer
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) nil)))
        (che-ui--insert-part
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
        (should-not (string-match-p che-attachment-directory visible))
        (goto-char (1+ image))
        (should (eq (get-text-property (point) 'keymap)
                    che-ui-attachment-map))
        (let ((attached (get-text-property (point) 'che-ui-attachment))
              opened)
          (should (che-content-part-p attached))
          (cl-letf (((symbol-function 'che-ui--open-attachment-part)
                     (lambda (part) (setq opened part))))
            (che-ui-open-attachment-at-point))
          (should (eq opened attached)))))))

(ert-deftest che-ui-transcript-caches-verified-inline-images ()
  "A redraw reuses one verified decode for an unchanged image payload."
  (che-test-with-temp-dir
   (let* ((che-attachment-directory (expand-file-name "attachments/" temp-dir))
          (part (che-content-attach-artifact
                 "image bytes" "plot.png" "image/png"
                 (che-content-artifact-provenance-create
                  'assistant "session-cache" "run-cache")))
          (original-file (symbol-function 'che-content-part-file))
          (file-reads 0)
          (decodes 0))
     (with-temp-buffer
       (setq-local che-ui--attachment-image-cache nil)
       (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
                 ((symbol-function 'che-content-part-file)
                  (lambda (value)
                    (setq file-reads (1+ file-reads))
                    (funcall original-file value)))
                 ((symbol-function 'create-image)
                  (lambda (&rest _)
                    (setq decodes (1+ decodes))
                    'verified-image)))
         (che-ui--insert-attachment-part part)
         (che-ui--insert-attachment-part part))
       (should (= 1 file-reads))
       (should (= 1 decodes))
       (goto-char (point-min))
       (should (eq 'verified-image (get-text-property (point) 'display)))))))

(ert-deftest che-ui-transcript-artifacts-survive-session-reload ()
  "A saved mixed answer redraws identically from durable session state."
  (che-test-with-temp-dir
   (let* ((che-session-directory (expand-file-name "sessions/" temp-dir))
          (che-attachment-directory (expand-file-name "attachments/" temp-dir))
          (session (che-session-create "Artifact Session" 'kimi))
          (artifact (che-content-attach-artifact
                     "payload" "result.bin" "application/octet-stream"
                     (che-content-artifact-provenance-create
                      'assistant (che-session-id session) "run-reload")))
          (parts (list (che-content-text-part "before") artifact
                       (che-content-text-part "after"))))
     (che-session-add-message
      session
      (make-che-message
       :id "answer-with-file" :role :assistant :content "beforeafter"
       :content-parts parts :timestamp (current-time)))
     (let (live)
       (with-temp-buffer
         (setq-local che--current-session session)
         (cl-letf (((symbol-function 'display-graphic-p)
                    (lambda (&optional _) nil)))
           (che-ui-setup-buffer session))
         (setq live (che-ui-transcript-test--visible)))
       (che-session-save session)
       (with-temp-buffer
         (let ((reloaded (che-session-load (che-session-id session))))
           (should reloaded)
           (setq-local che--current-session reloaded)
           (cl-letf (((symbol-function 'display-graphic-p)
                      (lambda (&optional _) nil)))
             (che-ui-setup-buffer reloaded))
           (should (equal live (che-ui-transcript-test--visible)))
           (should (string-match-p "\\[file\\] result.bin" live))))))))

(ert-deftest che-ui-transcript-provider-artifact-completes-the-user-workflow ()
  "One UI request persists, redraws, reloads and opens a provider artifact."
  (che-ui-transcript-test--with-run
      ((che-attachment-directory
        (expand-file-name "attachments/" temp-dir))
       (responses
        (list
         (list
          :content "Artifact ready."
          :provider-parts
          (list
           (che-content-provider-text-part "Artifact ready.")
           (che-content-provider-artifact-part
            (base64-encode-string "generated payload" t)
            "generated.txt" "text/plain"))))))
    (let* ((answer
            (seq-find
             (lambda (message)
               (eq 'ai-final (che-transcript-category message)))
             (reverse (che-session-messages session))))
           (parts (and answer (che-message-content-parts answer)))
           (artifact (cadr parts))
           (visible (che-ui-transcript-test--visible)))
      (should answer)
      (should (equal '(text file)
                     (mapcar #'che-content-part-type parts)))
      (should (equal "generated payload"
                     (with-temp-buffer
                       (insert-file-contents-literally
                        (che-content-part-file artifact))
                       (buffer-string))))
      (should (string-match-p "Artifact ready\\." visible))
      (should (string-match-p "\\[file\\] generated\\.txt" visible))
      (should-not (string-match-p che-attachment-directory visible))
      (goto-char che-ui--conversation-start)
      (should (search-forward "[file] generated.txt" che-ui--messages-end t))
      (let (opened)
        (cl-letf (((symbol-function 'che-ui--open-attachment-part)
                   (lambda (part) (setq opened part))))
          (che-ui-open-attachment-at-point))
        ;; ACK publication detaches Session records; identity is the full
        ;; artifact value, not the address of a previously rendered struct.
        (should (equal artifact opened)))
      (let ((before-reload visible))
        (che-ui-transcript-test--save-and-close session temp-dir)
        (let ((reloaded (che-session-load (che-session-id session))))
          (should reloaded)
          (setq-local che--current-session reloaded)
          (che-ui-setup-buffer reloaded)
          (should (equal before-reload
                         (che-ui-transcript-test--visible))))))))

(ert-deftest che-ui-transcript-live-answer-has-a-transient-identity ()
  "Partial stream text cannot look like committed assistant history."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Live identity" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (setq che-ui--live-response-content "Still arriving")
       (che-ui--render-live-region)
       (goto-char che-ui--conversation-start)
       (should (search-forward "Assistant (live):" che-ui--messages-end t))
       (should (eq (get-text-property (match-beginning 0) 'che-ui-role)
                   'assistant-live))
       (should-not
        (seq-find (lambda (message)
                    (eq (che-transcript-category message) 'ai-final))
                  (che-session-messages session)))
       (che-session-add-message
        session
        (che-transcript-stamp
         (make-che-message :id "assistant-1" :role :assistant
                            :content "Committed answer"
                            :timestamp (current-time))
         :category 'ai-final))
       (setq che-ui--live-response-content "")
       (che-ui--redraw-conversation)
       (goto-char che-ui--conversation-start)
       (should (search-forward "Assistant:" che-ui--messages-end t))
       (should-not (search-forward "Assistant (live):"
                                   che-ui--messages-end t))))))

(ert-deftest che-ui-transcript-interim-prose-is-italic ()
  "Prose on the way to the answer is meant to be read, not mistaken for it."
  (che-ui-transcript-test--with-run ()
    (should (eq (che-ui-transcript-test--face-of "Looking that up now")
                'che-transcript-interim))
    (should (eq (face-attribute 'che-transcript-interim :slant nil t)
                'italic))))

(ert-deftest che-ui-transcript-separates-the-answer-from-the-detail ()
  "Detail lines run together as one block, so the answer needs air.

Without it the answer's header reads as one more detail line."
  (che-ui-transcript-test--with-run ()
    (should (string-match-p "\n\nAssistant:"
                            (che-ui-transcript-test--visible)))))

(ert-deftest che-ui-transcript-detail-lines-stay-one-block ()
  "Consecutive detail is not broken up by blank lines."
  (che-ui-transcript-test--with-run ()
    (che-ui-toggle-all-folds)
    (should
     (string-match-p
      (concat "Tool result\n"
              "    Evidence ID: [^\n]+\n"
              "    Progress call ID: [^\n]+\n"
              "    echo:hi")
      (che-ui-transcript-test--visible)))))

(ert-deftest che-ui-transcript-renders-mdp-tool-results-as-documents ()
  "Expanded structured results use the shared Markdown document renderer."
  (with-temp-buffer
    (che-ui--insert-part
     '(:category ai-progress :work tool-result
       :content-format mdp
       :text "- status: opened\n- path: demo.el"))
    (goto-char (point-min))
    (should (search-forward "- status" nil t))
    (should (equal "•"
                   (get-text-property (match-beginning 0) 'display)))
    (should (search-forward "- path" nil t))))

(ert-deftest che-ui-transcript-the-answer-is-ordinary-text ()
  "The answer carries no detail face of its own."
  (che-ui-transcript-test--with-run ()
    (let ((face (che-ui-transcript-test--face-of "The answer is 42.")))
      (should-not (memq face '(che-transcript-interim
                               che-transcript-thinking
                               che-transcript-tool-call
                               che-transcript-tool-result
                               che-transcript-fold-row))))))

(ert-deftest che-ui-transcript-thinking-is-dim-and-folded-by-default ()
  "Reasoning is detail: dim, and behind a row until asked for."
  (should (eq (che-transcript-fold-style 'thinking) 'collapsed))
  (should (eq (che-transcript-fold-style 'tool-work) 'collapsed))
  (should (eq (che-transcript-fold-style 'interim) 'expanded))
  (should (eq (che-transcript-part-face '(:category ai-progress
                                           :work thinking))
              'che-transcript-thinking)))

(ert-deftest che-ui-transcript-reasoning-reaches-the-screen ()
  "Reasoning rides on the step that produced it, so it has to be drawn.

It lives in metadata rather than in a message of its own, which is what
keeps it out of a request; a display that only walked messages would
never show it at all."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Reasoning Session" 'kimi))
          (message (make-che-message :id "a-1" :role :assistant
                                      :content "Answer."
                                      :timestamp (current-time))))
     (che-transcript-set-reasoning message "Weighing two options.")
     (che-session-add-message session message)
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       ;; Folded by default, so the row is what shows.
       (should (string-match-p "Thinking" (che-ui-transcript-test--visible)))
       (che-ui-toggle-all-folds)
       (should (string-match-p "Weighing two options"
                               (che-ui-transcript-test--visible)))))))

;; ------------------------------------------------------------------
;; The live tail
;; ------------------------------------------------------------------

(ert-deftest che-ui-transcript-streaming-appends-only-the-delta ()
  "A reply arrives in many chunks; redrawing all of it each time is
quadratic, so the tail appends when the new text extends the old."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Stream Session" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-ui--render-response-state (current-buffer) che-ui--live-start
                                       "Hello" nil)
       (let ((body (plist-get che-ui--last-render :body-start)))
         (should body)
         (che-ui--render-response-state (current-buffer) che-ui--live-start
                                         "Hello there" nil)
         ;; Same body position means the text above it was not rewritten.
         (should (= (plist-get che-ui--last-render :body-start) body)))
       (should (string-match-p "Hello there"
                               (che-ui-transcript-test--visible)))))))

(ert-deftest che-ui-transcript-live-tail-does-not-eat-committed-steps ()
  "The tail is bounded below by the record, so it cannot overwrite it."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Bound Session" 'kimi)))
     (che-session-add-message
      session
      (make-che-message :id "user-1" :role :user :content "First question"
                         :timestamp (current-time)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-ui--render-response-state (current-buffer) che-ui--live-start
                                       "partial reply" nil)
       (let ((visible (che-ui-transcript-test--visible)))
         (should (string-match-p "First question" visible))
         (should (string-match-p "partial reply" visible)))))))

(ert-deftest che-ui-transcript-a-recorded-step-leaves-the-tail ()
  "Once a step is on the record the tail starts over, so the next chunk
cannot reach back over it."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Handoff Session" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-ui--render-response-state (current-buffer) che-ui--live-start
                                       "step one text" nil)
       (let ((tail-before (marker-position che-ui--live-start)))
         (che-session-add-message
          session
          (make-che-message :id "a-1" :role :assistant
                             :content "step one text"
                             :timestamp (current-time)))
         (setq che-ui--live-response-content "")
         (che-ui--redraw-conversation)
         (should (> (marker-position che-ui--live-start) tail-before))
         (che-ui--render-response-state (current-buffer) che-ui--live-start
                                         "step two text" nil)
         (let ((visible (che-ui-transcript-test--visible)))
           (should (string-match-p "step one text" visible))
           (should (string-match-p "step two text" visible))))))))

;; ------------------------------------------------------------------
;; Drawing a reply
;; ------------------------------------------------------------------

(defun che-ui-transcript-test--fenced (blocks)
  "Return BLOCKS paragraphs, each followed by a fenced code block."
  (mapconcat (lambda (index)
               (format "Paragraph %d.\n\n```elisp\n(marker %d)\n```\n\n"
                       index index))
             (number-sequence 1 blocks) ""))

(defun che-ui-transcript-test--draw-cost (blocks)
  "Return bytes allocated drawing a reply of BLOCKS blocks."
  (cl-flet ((allocated ()
              (let ((counts (memory-use-counts)))
                (+ (* 16 (nth 0 counts)) (* 8 (nth 2 counts)) (nth 4 counts)))))
    (let ((content (che-ui-transcript-test--fenced blocks)))
      (with-temp-buffer
        (let ((before (allocated)))
          (che-ui--insert-formatted-response content)
          (- (allocated) before))))))

(ert-deftest che-ui-transcript-drawing-a-reply-is-linear-in-its-length ()
  "Drawing searched a fresh copy of the text that remained, per block.

Two copies per block, so a reply cost its length times its number of
blocks: 320KB of prose and code allocated 986MB and took 592ms, ten times
a collection threshold to draw one reply once.  Nothing about that is
visible at the size of a test, so what is asserted is the shape: four
times the text may not cost sixteen times as much."
  (let ((small (che-ui-transcript-test--draw-cost 200))
        (large (che-ui-transcript-test--draw-cost 800)))
    (should (> small 0))
    (should (< large (* 8 small)))))

(ert-deftest che-ui-transcript-a-drawn-reply-keeps-its-blocks-and-prose ()
  "Faces on the blocks, and everything between them still there."
  (with-temp-buffer
    (che-ui--insert-formatted-response
     "Before.\n\n```elisp\n(one)\n```\n\nBetween.\n\n```\n(two)\n```\n\nAfter.")
    (let ((text (buffer-string)))
      (dolist (part '("Before." "(one)" "Between." "(two)" "After."))
        (should (string-match-p (regexp-quote part) text))))
    (goto-char (point-min))
    (should (search-forward "(one)" nil t))
    ;; A language names the block, so it is drawn as code.
    (should (eq (get-text-property (match-beginning 0) 'face)
                'che-code-block-face))))

(ert-deftest che-ui-transcript-an-unclosed-block-is-drawn-as-it-arrived ()
  "The half-arrived block of a reply still streaming."
  (with-temp-buffer
    (che-ui--insert-formatted-response "Text.\n\n```elisp\n(unfinished")
    (should (equal (buffer-string) "Text.\n\n```elisp\n(unfinished"))))

(ert-deftest che-ui-transcript-a-batched-update-can-carry-whole-code-blocks ()
  "The stream now publishes in fewer, larger steps as a reply grows.

Accumulating a reply cost 165 times its own size when every piece was
handed over, so the agent hands over less often once the reply is long --
which means one update now carries what a dozen used to.  With small
pieces a fence spanned several updates and only the last one closed it;
with a large one a single update opens and closes many.  The append
resumes from a fence-safe point in the *old* text, so all of the new text
has to be drawn however much of it arrives at once."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Batched Session" 'kimi))
          (reply (mapconcat
                  (lambda (index)
                    (format "Paragraph %d.\n\n```elisp\n(marker %d)\n```\n\n"
                            index index))
                  (number-sequence 1 40) "")))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       ;; Handed over the way the accumulator hands it over: every update
       ;; is the whole reply so far, and the steps grow with it.
       (let ((published 0))
         (while (< published (length reply))
           (setq published (min (length reply)
                                (+ published (max 200 (/ published 8)))))
           (che-ui--render-response-state (current-buffer)
                                           che-ui--live-start
                                           (substring reply 0 published)
                                           nil)))
       (let ((visible (che-ui-transcript-test--visible)))
         (dolist (index '(1 2 20 39 40))
           (should (string-match-p (format "Paragraph %d\\." index) visible))
           (should (string-match-p (format "(marker %d)" index) visible))))))))

;; ------------------------------------------------------------------
;; Where the cursor is left
;; ------------------------------------------------------------------

(ert-deftest che-ui-transcript-a-redraw-does-not-throw-point-to-the-top ()
  "Reported from a long reply: the cursor jumped to the conversation's
first line the moment a step was recorded.

Following the output leaves point at the end of the live tail, which is
inside the region a redraw deletes. The marker `save-excursion' keeps
collapses to the start of the deletion, and re-insertion leaves it there,
so the cursor came back at the top of everything that had just been
drawn."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Point Session" 'kimi)))
     (che-session-add-message
      session
      (make-che-message :id "u-1" :role :user :content "A question"
                         :timestamp (current-time)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-ui--render-response-state (current-buffer) che-ui--live-start
                                       "a reply being streamed" nil)
       ;; Where following the output puts it.
       (goto-char che-ui--messages-end)
       (che-session-add-message
        session
        (make-che-message :id "a-1" :role :assistant
                           :content "a reply being streamed"
                           :timestamp (current-time)))
       (setq che-ui--live-response-content "")
       (che-ui--redraw-conversation)
       (should (= (point) (marker-position che-ui--messages-end)))
       (should (> (point) (marker-position che-ui--conversation-start)))))))

(ert-deftest che-ui-transcript-a-redraw-leaves-a-typing-cursor-alone ()
  "Point outside the redrawn region stays exactly where it was, which is
the reason the region is bounded in the first place."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Typing Session" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char (point-max))
       (che-session-add-message
        session
        (make-che-message :id "u-1" :role :user :content "Typed while busy"
                           :timestamp (current-time)))
       (che-ui--redraw-conversation)
       ;; The conversation above grew, so the input moved; the cursor
       ;; moved with it rather than being left behind in the transcript.
       (should (= (point) (point-max)))))))

(ert-deftest che-ui-transcript-appends-a-recorded-message-without-rewriting-history ()
  "A recorded message joins the display without mutating older text."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Stable append" 'kimi))
          (first (make-che-message
                  :id "stable-u-1" :role :user :content "Read this first"
                  :timestamp (current-time))))
     (che-session-add-message session first)
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (let* ((old-end (marker-position che-ui--live-start))
              (snapshot (buffer-substring
                         (marker-position che-ui--conversation-start)
                         old-end)))
         (goto-char (marker-position che-ui--conversation-start))
         (search-forward "Read this first" old-end)
         (let ((reader-point (point)))
           (che-session-add-message
            session
            (make-che-message
             :id "stable-a-1" :role :assistant :content "Appended answer"
             :timestamp (current-time)))
           (che-ui--redraw-conversation)
           (should (= reader-point (point)))
           (should (equal snapshot
                          (buffer-substring
                           (marker-position che-ui--conversation-start)
                           old-end)))
           (goto-char old-end)
           (search-forward "Appended answer" che-ui--live-start)
           (should (equal (get-text-property (1- (point))
                                            'che-ui-message-id)
                          "stable-a-1"))))))))

(ert-deftest che-ui-transcript-survives-one-thousand-live-redraws ()
  "Live output preserves committed text, properties, point and prompt."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Stable stress" 'kimi)))
     (che-session-add-message
      session
      (make-che-message
       :id "stable-u" :role :user :content "Historical question"
       :timestamp (current-time)))
     (che-session-add-message
      session
      (make-che-message
       :id "stable-a" :role :assistant :content "Historical answer"
       :timestamp (current-time)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char (point-max))
       (insert "draft remains")
       (let* ((committed-end (marker-position che-ui--live-start))
              (snapshot
               (buffer-substring
                (marker-position che-ui--conversation-start) committed-end)))
         (goto-char (marker-position che-ui--conversation-start))
         (search-forward "Historical question" committed-end)
         (let ((reader-point (point)))
           (dotimes (index 1000)
             (setq che-ui--live-response-content
                   (format "## Live update\n\nchunk %d" index))
             (che-ui--render-live-region))
           (should (= reader-point (point)))
           (should (equal snapshot
                          (buffer-substring
                           (marker-position che-ui--conversation-start)
                           committed-end)))
           (should (equal (che-ui--input-text) "draft remains"))
           (should (che-ui--input-prompt-bounds))
           (goto-char (marker-position che-ui--conversation-start))
           (search-forward "Historical answer" committed-end)
           (should (eq (get-text-property (1- (point))
                                         'che-ui-committed-message)
                       t))))))))

(ert-deftest che-ui-transcript-permits-explicit-fold-redraw ()
  "A reader can still change a fold despite automatic redraw immutability."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Stable fold" 'kimi))
          (message
           (make-che-message
            :id "stable-tool" :role :assistant :content "working"
            :timestamp (current-time))))
     (che-transcript-stamp message :turn 1 :step 1
                            :category 'ai-progress :work 'thinking)
     (che-session-add-message session message)
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char (marker-position che-ui--conversation-start))
       (should (get-text-property (point) 'che-ui-fold-group))
       (che-ui-toggle-fold)
       (should (string-match-p "working" (buffer-string)))))))

(ert-deftest che-ui-transcript-rebuilds-after-a-non-append-record-change ()
  "A replaced durable prefix is drawn again instead of left stale.

The append path can only add; when the record itself changed shape the
transcript is rebuilt from the record, because showing text the session no
longer holds is worse than moving a reading position in the rare case that
the record was edited or truncated."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Record change" 'kimi))
          (first
           (make-che-message
            :id "original" :role :user :content "Original text"
            :timestamp (current-time)))
          emitted)
     (che-session-add-message session first)
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (setf (che-session-messages session)
             (list
              (make-che-message
               :id "replacement" :role :user
               :content "Replacement text" :timestamp (current-time))))
       (cl-letf (((symbol-function 'che-event-emit)
                  (lambda (type &rest arguments)
                    (setq emitted (cons type arguments)))))
         (che-ui--redraw-conversation))
       (should (string-match-p "Replacement text" (buffer-string)))
       (should-not (string-match-p "Original text" (buffer-string)))
       (should (eq (car emitted) 'presentation-invariant-repaired))
       (should
        (equal
         (alist-get 'repair (plist-get (cdr emitted) :payload))
         "rebuilt-from-record"))))))

(ert-deftest che-ui-transcript-an-automatic-redraw-renders-only-new-messages ()
  "An append costs one message of rendering, not the whole transcript.

Re-rendering every committed message on every recorded step is what makes a
long conversation pay its own length again for each tool result, so the
automatic path must not touch what is already drawn."
  (che-test-with-temp-dir
   (let ((session (che-session-create "Append cost" 'kimi)))
     (dotimes (index 30)
       (che-session-add-message
        session
        (make-che-message :id (format "m-%d" index) :role :assistant
                           :content (format "message %d" index)
                           :timestamp (current-time))))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-session-add-message
        session
        (make-che-message :id "m-new" :role :assistant
                           :content "the newly recorded step"
                           :timestamp (current-time)))
       (let* ((original (symbol-function 'che-ui--insert-message))
              (rendered nil))
         (cl-letf (((symbol-function 'che-ui--insert-message)
                    (lambda (message)
                      (push (che-message-id message) rendered)
                      (funcall original message))))
           (che-ui--redraw-conversation))
         (should (equal rendered '("m-new"))))))))

(ert-deftest che-ui-transcript-preserves-one-thousand-message-boundaries ()
  "A long stable transcript retains every role and message boundary."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save nil)
          (session (che-session-create "Stable boundaries" 'kimi)))
     (che-session-add-message
      session
      (che-transcript-stamp
       (make-che-message
        :id "stable-anchor" :role :user :content "Reader anchor"
        :timestamp (current-time))
       :turn 1 :step 0 :category 'user))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char (marker-position che-ui--input-overlay))
       (insert "boundary draft")
       (goto-char (marker-position che-ui--conversation-start))
       (search-forward "Reader anchor")
       (let ((reader-point (point)))
         (dotimes (index 1000)
           (let* ((kind (% index 3))
                  (message
                   (make-che-message
                    :id (format "stable-boundary-%d" index)
                    :role (if (= kind 0) :user :assistant)
                    :content (format "Boundary message %d" index)
                    :timestamp (current-time))))
             (che-transcript-stamp
              message :turn (+ index 2) :step (if (= kind 0) 0 1)
              :category (pcase kind
                          (0 'user)
                          (1 'ai-final)
                          (_ 'ai-progress))
              :work (and (= kind 2) 'thinking))
             (che-session-add-message session message)
             (che-ui--redraw-conversation)))
         (should (= reader-point (point)))
         (should (equal (che-ui--input-text) "boundary draft"))
         (should (che-ui--input-prompt-bounds))
         (let ((position (marker-position che-ui--conversation-start))
               (end (marker-position che-ui--live-start))
               message-ids
               user-face
               assistant-face)
           (while (< position end)
             (when-let ((id (get-text-property
                             position 'che-ui-message-id)))
               (push id message-ids))
             (pcase (get-text-property position 'face)
               ('che-ui-role-user (setq user-face t))
               ('che-ui-role-assistant (setq assistant-face t)))
             (setq position
                   (or (next-property-change position nil end) end)))
           (should (= (length (delete-dups message-ids)) 1001))
           (should user-face)
           (should assistant-face)))))))

(defun che-ui-transcript-test--reader-state (lines)
  "Return a captured window state for a reader parked LINES into history.

Built by hand: a batch frame has no real display, so `window-end' cannot say
whether a window was following, and the restore path is exactly what is under
test here."
  (goto-char che-ui--conversation-start)
  (forward-line lines)
  (let ((start (point)))
    (list (list :window (selected-window)
                :follow nil
                :input-point nil
                :point (copy-marker start t)
                :start (copy-marker start t)
                :point-live-offset nil
                :start-live-offset nil
                :start-anchor (che-ui--message-anchor start)))))

(ert-deftest che-ui-transcript-a-reader-anchor-names-the-message-and-line ()
  "A reader's place is named by message and line, not by a bare marker.

Only a rebuild deletes committed text.  A marker inside the deleted region
collapses to its beginning, so the reader who was twelve lines into the
transcript came back at the top; naming the message and the line survives the
rewrite.  (Whether the window visibly stays put is what the graphical gate in
`tests/live/' measures; a batch frame has no display to measure.)"
  (che-test-with-temp-dir
   (let ((session (che-session-create "Rebuild reader" 'kimi)))
     (dotimes (index 30)
       (che-session-add-message
        session
        (make-che-message :id (format "m-%d" index)
                           :role (if (zerop (% index 2)) :user :assistant)
                           :content (format "message %d" index)
                           :timestamp (current-time))))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char che-ui--conversation-start)
       (forward-line 12)
       (let* ((anchor (che-ui--message-anchor (point)))
              (expected (point)))
         (should anchor)
         (should (equal "m-12" (car anchor)))
         (should (= 0 (cdr anchor)))
         (che-ui--redraw-conversation t)
         (should (= expected (che-ui--message-anchor-position anchor)))
         ;; A position that is not inside a drawn message has no anchor, so
         ;; the input area and the tail never invent one.
         (should-not (che-ui--message-anchor che-ui--live-start)))))))

(ert-deftest che-ui-transcript-toggling-a-fold-leaves-the-reader-on-the-row ()
  "Folding a row does not move point off the row being folded."
  (che-ui-transcript-test--with-run ()
    (goto-char che-ui--conversation-start)
    (should (text-property-search-forward 'che-ui-fold-group))
    (goto-char (previous-single-property-change (point) 'che-ui-fold-group))
    (let ((group (get-text-property (point) 'che-ui-fold-group)))
      (che-ui-toggle-fold)
      (should (equal group (get-text-property (point) 'che-ui-fold-group))))))

(provide 'test-che-ui-transcript)
;;; test-che-ui-transcript.el ends here
