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

(provide 'test-p2-unit)
;;; test-p2-unit.el ends here
