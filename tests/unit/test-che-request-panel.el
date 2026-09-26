;;; test-che-request-panel.el --- Tests for request panel -*- lexical-binding: t -*-

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-request-panel)

(ert-deftest che-request-panel-update-renders-request-and-tool-events ()
  "Test the request panel renders diagnostics and tool steps."
  (let ((che-request-diagnostics--traces (make-hash-table :test 'equal))
        panel-buffer)
    (puthash "req-panel"
             (make-che-request-trace
              :id "req-panel"
              :mode 'chat
              :provider 'kimi
              :model 'kimi
              :phase 'tool-loop
              :started-at (current-time)
              :updated-at (current-time)
              :events '((:type request-dispatched :summary "Dispatch")
                        (:type tool-loop-step :summary "Resolving tool step 1")))
             che-request-diagnostics--traces)
    (with-temp-buffer
      (setq panel-buffer
            (che-request-panel--buffer (current-buffer)))
      (che-request-panel-update
       (current-buffer)
       "req-panel"
       '((:type tool-call :index 1 :tool "files_find")
         (:type tool-result :index 1 :result-summary "3 matches")))
      (with-current-buffer panel-buffer
        (goto-char (point-min))
        (should (search-forward "Request Panel" nil t))
        (should (search-forward "Request: req-panel" nil t))
        (should (search-forward "Tool Call 1: files_find" nil t))
        (should (search-forward "Tool Result 1: 3 matches" nil t))
        (should (search-forward "tool-loop-step" nil t))))))

(ert-deftest che-request-panel-toggle-closes-open-panel ()
  "Test toggling closes an already open request panel."
  (let ((che-request-diagnostics--traces (make-hash-table :test 'equal))
        displayed)
    (puthash "req-panel"
             (make-che-request-trace
              :id "req-panel"
              :mode 'chat
              :provider 'kimi
              :model 'kimi
              :phase 'waiting
              :started-at (current-time)
              :updated-at (current-time))
             che-request-diagnostics--traces)
    (with-temp-buffer
      (cl-letf (((symbol-function 'display-buffer-in-side-window)
                 (lambda (buffer _alist)
                   (setq displayed buffer)
                   (display-buffer buffer))))
        (che-request-panel-toggle (current-buffer) "req-panel" nil)
        (should (bufferp displayed))
        (che-request-panel-toggle (current-buffer) "req-panel" nil)
        (should-not (get-buffer (che-request-panel--buffer-name (current-buffer))))))))

(ert-deftest che-request-panel-renders-approval-context-and-authorization ()
  "Test the panel renders approval decisions and exact authorization creation."
  (let ((che-request-diagnostics--traces (make-hash-table :test 'equal))
        panel-buffer)
    (puthash "req-panel"
             (make-che-request-trace
              :id "req-panel"
              :mode 'chat
              :provider 'kimi
              :model 'kimi
              :phase 'tool-loop
              :started-at (current-time)
              :updated-at (current-time))
             che-request-diagnostics--traces)
    (with-temp-buffer
      (setq panel-buffer
            (che-request-panel--buffer (current-buffer)))
      (che-request-panel-update
       (current-buffer)
       "req-panel"
       '((:type approval-pending
          :index 1
          :tool "shell_execute"
          :command "rg -n StickerManager ."
          :actions ("C-c C-a once"
                    "C-c C-s session"
                    "C-c C-r remember exact operation"
                    "C-c C-d deny")
          :options (("allow once" . allow-once)
                    ("allow this exact operation for session" . allow-session)
                    ("remember this exact operation" . allow-operation)
                    ("deny" . deny)))
         (:type approval
          :index 1
          :tool "shell_execute"
          :command "rg -n StickerManager ."
          :decision allow-operation)
         (:type authorization-created
          :index 1
          :authorization-id "authorization-1"
          :operation "shell_execute"
          :storage persistent
          :remaining-uses 32)))
      (with-current-buffer panel-buffer
        (goto-char (point-min))
        (should (search-forward "Approval Pending 1: shell_execute" nil t))
        (should (search-forward "Command: rg -n StickerManager ." nil t))
        (should (search-forward "Choices: allow once, allow this exact operation for session, remember this exact operation, deny" nil t))
        (should (search-forward "Actions: C-c C-a once, C-c C-s session, C-c C-r remember exact operation, C-c C-d deny" nil t))
        (should (search-forward "Approval 1: allow-operation" nil t))
        (should (search-forward "Authorization 1: shell_execute (persistent, 32 uses)" nil t))))))

(ert-deftest che-request-panel-renders-directory-approval-context ()
  "Test the request panel renders directory-scoped approval context."
  (let ((che-request-diagnostics--traces (make-hash-table :test 'equal))
        panel-buffer
        (directory "/tmp/project/docs/"))
    (puthash "req-panel"
             (make-che-request-trace
              :id "req-panel"
              :mode 'chat
              :provider 'kimi
              :model 'kimi
              :phase 'tool-loop
              :started-at (current-time)
              :updated-at (current-time))
             che-request-diagnostics--traces)
    (with-temp-buffer
      (setq panel-buffer
            (che-request-panel--buffer (current-buffer)))
      (che-request-panel-update
       (current-buffer)
       "req-panel"
       `((:type approval-pending
          :index 1
          :tool "files_write"
          :directory ,directory
          :actions ("C-c C-a once"
                    "C-c C-s session"
                    "C-c C-r remember exact operation"
                    "C-c C-d deny")
          :options (("allow once" . allow-once)
                    ("allow this exact operation for session" . allow-session)
                    ("remember this exact operation" . allow-operation)
                    ("deny" . deny)))
         (:type approval
          :index 1
          :tool "files_write"
          :directory ,directory
          :decision allow-session)
         (:type authorization-created
          :index 1
          :authorization-id "authorization-2"
          :operation "files_write"
          :storage session
          :remaining-uses 32)))
      (with-current-buffer panel-buffer
        (goto-char (point-min))
        (should (search-forward "Directory: /tmp/project/docs/" nil t))
        (should (search-forward "remember this exact operation" nil t))
        (should (search-forward "Approval 1: allow-session" nil t))
        (should (search-forward "Authorization 1: files_write (session, 32 uses)" nil t))))))

(ert-deftest che-request-panel-renders-live-stream-summary ()
  "Test the request panel shows live stream freshness and recent activity."
  (let ((che-request-diagnostics--traces (make-hash-table :test 'equal))
        (che-request-diagnostics-stall-threshold 60)
        panel-buffer
        (now (current-time)))
    (puthash "req-panel"
             (make-che-request-trace
              :id "req-panel"
              :mode 'code
              :provider 'kimi-code
              :model 'kimi-code
              :phase 'streaming
              :started-at now
              :updated-at now
              :transport 'stream
              :process 'proc
              :stream-chunk-count 7
              :last-chunk-at now
              :last-event '(:type stream-chunk :summary "Received 7 streamed chunks")
              :events '((:type stream-chunk :summary "Received 7 streamed chunks")))
             che-request-diagnostics--traces)
    (cl-letf (((symbol-function 'che-request-diagnostics--process-live-p)
               (lambda (_obj) t)))
      (with-temp-buffer
        (setq panel-buffer
              (che-request-panel--buffer (current-buffer)))
        (che-request-panel-update (current-buffer) "req-panel" nil)
        (with-current-buffer panel-buffer
          (goto-char (point-min))
          (should (search-forward "Live: streaming" nil t))
          (should (search-forward "Chunks: 7" nil t))
          (should (search-forward "Chunk age:" nil t))
          (should (search-forward "Last event: Received 7 streamed chunks" nil t)))))))

(ert-deftest che-request-panel-collapses-old-events ()
  "Test the panel hides earlier events beyond the display cap."
  (let ((che-request-diagnostics--traces (make-hash-table :test 'equal))
        (che-request-panel-max-events 3)
        panel-buffer)
    (puthash "req-cap"
             (make-che-request-trace
              :id "req-cap"
              :mode 'chat
              :provider 'kimi
              :model 'kimi
              :phase 'tool-loop
              :started-at (current-time)
              :updated-at (current-time)
              :events (nreverse
                       (cl-loop for i from 1 to 8
                                collect (list :type 'stream-chunk
                                              :time (current-time)
                                              :summary (format "chunk %d" i)))))
             che-request-diagnostics--traces)
    (with-temp-buffer
      (setq panel-buffer (che-request-panel--buffer (current-buffer)))
      (che-request-panel-update (current-buffer) "req-cap" nil)
      (with-current-buffer panel-buffer
        (goto-char (point-min))
        (should (search-forward "5 earlier events hidden" nil t))
        (should (search-forward "chunk 8" nil t))
        (should-not (search-forward "chunk 1[^0-9]" nil t))))))

(provide 'test-che-request-panel)
