;;; test-che-context-view.el --- Tests for folded exchange JSON -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-context-view)
(require 'che-session)
(require 'che-transcript)

(defun che-context-view-test--session ()
  "Return a session with one user message and one assistant exchange."
  (let ((session (che-session-create "exchange")))
    (che-session-add-message
     session
     (che-transcript-stamp
      (make-che-message
       :id "user-1"
       :role :user
       :content "hello from user"
       :timestamp (current-time))
      :turn 1 :category 'user))
    (che-session-add-message
     session
     (che-transcript-stamp
      (make-che-message
       :id "assistant-1"
       :role :assistant
       :content "done"
       :timestamp (current-time)
       :raw-request "{\"model\":\"m\",\"system\":\"be brief\",\"tools\":[{\"name\":\"read\"}],\"messages\":[{\"role\":\"user\",\"content\":\"hello from user\"}]}"
       :raw-response "{\"choices\":[{\"finish_reason\":\"stop\"}]}")
      :turn 1 :step 1 :category 'ai-progress))
    (che-session-add-message
     session
     (che-transcript-stamp
      (make-che-message
       :id "assistant-2"
       :role :assistant
       :content "done"
       :timestamp (current-time)
       :raw-request "{\"model\":\"m\",\"messages\":[{\"role\":\"tool\"}]}"
       :raw-response "{\"choices\":[{\"finish_reason\":\"stop\",\"step\":2}]}")
      :turn 1 :step 2 :category 'ai-final))
    session))

(defun che-context-view-test--visible (marker)
  "Return non-nil when MARKER's text is currently shown."
  (with-current-buffer "*chat context*"
    (goto-char (point-min))
    (let ((pos (search-forward marker nil t)))
      (and pos (not (invisible-p (match-beginning 0)))))))

(ert-deftest che-context-view-opens-folded-request-and-response ()
  "User and assistant exchanges start folded and open on demand."
  (let ((session (che-context-view-test--session)))
    (should (commandp 'che-context-view-open))
    (che-context-view-open session)
    (with-current-buffer "*chat context*"
      (should (eq major-mode 'che-context-view-mode))
      (should (string-match-p "User request" (buffer-string)))
      (should (string-match-p "Assistant request" (buffer-string)))
      (should (string-match-p "be brief" (buffer-string)))
      (should (string-match-p "\"name\": \"read\"" (buffer-string)))
      (should (string-match-p "finish_reason" (buffer-string)))
      (should-not (string-match-p "contentParts" (buffer-string))))
    (should-not (che-context-view-test--visible "be brief"))
    (should-not (che-context-view-test--visible "\"step\": 2"))
    (with-current-buffer "*chat context*"
      (goto-char (point-min))
      (search-forward "Assistant request")
      (search-forward "Response")
      (che-context-view-toggle))
    (should (che-context-view-test--visible "\"step\": 2"))
    (should-not (che-context-view-test--visible "be brief"))))

(ert-deftest che-context-view-keys-all-call-something ()
  "Every key the exchange view binds names a defined command."
  (should (fboundp 'che-context-view-mode))
  (let (unbound)
    (map-keymap
     (lambda (_event definition)
       (let ((command (and (symbolp definition) definition)))
         (when (and command (not (fboundp command)))
           (push command unbound))))
     che-context-view-mode-map)
    (should-not unbound)))
