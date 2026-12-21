;;; test-p2-unit.el --- P2 protective unit tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Compact protective unit tests locking down P2 guarantees:
;;   - Daemon after-seq query & Last-Event-ID parsing
;;   - Daemon structured SSE frame serialization
;;   - ACP bidirectional permission table setup

;;; Code:

(require 'ert)
(require 'che)
(require 'che-host)
(require 'che-types)
(require 'che-base-daemon)
(require 'che-base-acp-server)
(require 'che-session)

(ert-deftest che-p2-unit-daemon-after-seq-and-sse-frame ()
  "Daemon parses ?after=<seq> and Last-Event-ID and encodes structured SSE frames."
  (should (= (che-base-daemon--parse-after-seq "/events?after=42" "") 42))
  (should (= (che-base-daemon--parse-after-seq "/events" "Last-Event-ID: 19\r\n") 19))
  (should-not (che-base-daemon--parse-after-seq "/events" ""))
  (let ((frame (che-base-daemon--serialize-event
                7 "gen-1" (list :type 'text_delta :text "hi" :run-id "r1" :session-id "s1"))))
    (should (string-prefix-p "id: 7\ndata: " frame))
    (should (string-match-p "\"seq\":7" frame))
    (should (string-match-p "\"generation\":\"gen-1\"" frame))
    (should (string-match-p "\"text\":\"hi\"" frame))))

(ert-deftest che-p2-unit-acp-state-permission-table ()
  "ACP server state initializes pending-permissions hash table cleanly."
  (let ((st (che-base-acp-create-server-state nil)))
    (should (hash-table-p (plist-get st :pending-permissions)))
    (should (= (plist-get st :next-perm-id) 0))))

(ert-deftest che-p2-unit-daemon-rich-sse-tool-result ()
  "Daemon SSE frame preserves stream, error, and structured tool_result payload."
  (let* ((tr (che-tool-result-create :call-id "c9" :name "bash" :ok t :duration-ms 42 :content "out9"))
         (frame (che-base-daemon--serialize-event
                 11 "gen-2" (list :type 'tool_done :stream 'stdout :result tr :run-id "r9" :session-id "s9"))))
    (should (string-match-p "\"seq\":11" frame))
    (should (string-match-p "\"stream\":\"stdout\"" frame))
    (should (string-match-p "\"duration_ms\":42" frame))
    (should (string-match-p "\"content\":\"out9\"" frame))))

(ert-deftest che-p2-unit-session-rename-persists-label ()
  "Renaming a session appends a title label that survives reopen."
  (let* ((tmp (make-temp-file "che-p2-rn-" t))
         (sess (che-session-create :profile "p2u" :cwd tmp :title "initial" :provider 'deepseek :root tmp)))
    (unwind-protect
        (progn
          (che-session-rename sess "updated-title")
          (let ((reopened (che-session-open (che-session-dir sess) tmp)))
            (should (string= (che-session-title reopened) "updated-title"))
            (should (eq (che-session-provider reopened) 'deepseek))))
      (delete-directory tmp t))))

(provide 'test-p2-unit)
;;; test-p2-unit.el ends here
