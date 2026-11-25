;;; test-m1-unit.el --- Protective unit tests for M1 compaction, web & MCP -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-types)
(require 'che-context)
(require 'che-tools)
(require 'che-mcp)

(ert-deftest che-m1-unit-compaction-cut-guards ()
  "Safe cut index never lands directly on an orphan tool_result."
  (let* ((e0 (che-session-entry-create :id "e0" :type 'user :payload '((text . "hello"))))
         (e1 (che-session-entry-create :id "e1" :type 'assistant
                                       :payload '((text . "") (tool_calls . [((id . "1") (name . "read"))]))))
         (e2 (che-session-entry-create :id "e2" :type 'tool_result :payload '((call_id . "1") (content . "ok"))))
         (e3 (che-session-entry-create :id "e3" :type 'user :payload '((text . "next"))))
         (entries (list e0 e1 e2 e3))
         (cut (che-context-compact--safe-cut-index entries 4)))
    (when (< cut (length entries))
      (should-not (eq (che-session-entry-type (nth cut entries)) 'tool_result)))))

(ert-deftest che-m1-unit-web-validation-and-mcp-closed-pending ()
  "web_fetch rejects invalid URL scheme; closing MCP rejects all pending callbacks."
  (let ((reg (che-tools-default-registry))
        (res nil)
        (cb-msg nil)
        (srv (che-mcp-server-create :name "x" :transport 'stdio
                                    :pending (make-hash-table :test 'eql)
                                    :next-id 0 :buf "" :status 'ready)))
    (che-tools-dispatch
     reg (che-tool-call-create :id "w-bad" :name "web_fetch" :arguments '((url . "file:///etc/passwd")))
     nil (lambda (r) (setq res r)))
    (should res)
    (should-not (che-tool-result-ok res))
    (puthash 99 (lambda (m) (setq cb-msg m)) (che-mcp-server-pending srv))
    (che-mcp-close-server srv)
    (should (che-types-alist-get cb-msg 'error))))

(provide 'test-m1-unit)
;;; test-m1-unit.el ends here
