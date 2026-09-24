;;; test-chat-tool-forge.el --- Tests for tool forge -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors

;; Author: chat.el contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Unit tests for tool forging functionality.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'chat-tool-forge)

;; ------------------------------------------------------------------
;; Tool Structure
;; ------------------------------------------------------------------

(ert-deftest chat-forged-tool-structure-works ()
  "Test that forged tool struct can be created."
  (let ((tool (make-chat-forged-tool
               :id 'test-tool
               :name "Test Tool"
               :description "A test tool"
               :language 'elisp
               :source-code "(defun test () \"hello\")")))
    (should (chat-forged-tool-p tool))
    (should (eq (chat-forged-tool-id tool) 'test-tool))
    (should (string= (chat-forged-tool-name tool) "Test Tool"))
    (should (eq (chat-forged-tool-language tool) 'elisp))))

;; ------------------------------------------------------------------
;; Tool Registry
;; ------------------------------------------------------------------

(ert-deftest chat-tool-forge-register-adds-tool ()
  "Test registering a tool adds it to registry."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge-directory temp-dir))
     (let ((tool (make-chat-forged-tool
                 :id 'my-tool
                 :name "My Tool"
                 :language 'elisp
                 :owner 'test :sensitivity 'project :effects '(read)
                 :source-code "(lambda () t)")))
       (chat-tool-forge-register tool)
       (should (chat-tool-forge-get 'my-tool))
       (with-temp-buffer
         (insert-file-contents (expand-file-name "my-tool.el" temp-dir))
         (should-not (re-search-forward
                      "^;;; \\(version\\|created\\):" nil t)))))))

(ert-deftest chat-tool-forge-does-not-save-tool-without-source ()
  "Test registering a built in tool does not write an empty file."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge-directory temp-dir))
     (chat-tool-forge-register
      (make-chat-forged-tool
       :id 'built-in-tool
       :name "Built In Tool"
       :language 'elisp
       :owner 'test :sensitivity 'project :effects '(read)
       :compiled-function (lambda () "ok")
       :is-active t
       :usage-count 0))
     (should-not (file-exists-p (expand-file-name "built-in-tool.el" temp-dir))))))

(ert-deftest chat-tool-forge-register-requires-canonical-permissions ()
  "Registration refuses incomplete, unknown, or ambiguous permissions."
  (dolist (tool
           (list
            (make-chat-forged-tool
             :id 'missing-owner :name "Missing Owner" :language 'elisp
             :sensitivity 'project :effects '(read))
            (make-chat-forged-tool
             :id 'missing-sensitivity :name "Missing Sensitivity"
             :language 'elisp :owner 'test :effects '(read))
            (make-chat-forged-tool
             :id 'missing-effects :name "Missing Effects" :language 'elisp
             :owner 'test :sensitivity 'project)
            (make-chat-forged-tool
             :id 'unknown-sensitivity :name "Unknown Sensitivity"
             :language 'elisp :owner 'test :sensitivity 'mystery
             :effects '(read))
            (make-chat-forged-tool
             :id 'unknown-effect :name "Unknown Effect" :language 'elisp
             :owner 'test :sensitivity 'project :effects '(teleport))
            (make-chat-forged-tool
             :id 'duplicate-effect :name "Duplicate Effect" :language 'elisp
             :owner 'test :sensitivity 'project :effects '(read read))))
    (should-error (chat-tool-forge-register tool))))

(ert-deftest chat-tool-forge-rejects-incomplete-permission-declaration ()
  "A persisted tool without canonical permissions is not registered."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge-directory temp-dir)
         (chat-tool-forge--registry (make-hash-table :test 'eq)))
     (with-temp-file (expand-file-name "empty-tool.el" temp-dir)
       (insert ";;; chat-tool: empty-tool\n")
       (insert ";;; name: Empty Tool\n")
       (insert ";;; description: Empty tool\n")
       (insert ";;; language: elisp\n")
       (insert ";;; parameters: []\n")
       (insert ";;; permissions: {\"owner\":null,\"sensitivity\":null,")
       (insert "\"effects\":[],\"idempotency\":null,")
       (insert "\"capabilityFields\":[]}\n\n"))
     (chat-tool-forge-load-all)
     (should-not (chat-tool-forge-get 'empty-tool)))))

(ert-deftest chat-tool-forge-rejects-versioned-persistence-header ()
  "An obsolete versioned forged tool is not migrated or guessed."
  (chat-test-with-temp-dir
   (let ((file (expand-file-name "old-tool.el" temp-dir)))
     (with-temp-file file
       (insert ";;; chat-tool: old-tool\n")
       (insert ";;; name: Old Tool\n")
       (insert ";;; description: Old tool\n")
       (insert ";;; language: elisp\n")
       (insert ";;; version: 1.0.0\n"))
     (should-error (chat-tool-forge--load-from-file file)))))

(ert-deftest chat-tool-forge-rejects-malformed-persistence-json ()
  "Malformed current-shape metadata fails instead of becoming nil defaults."
  (chat-test-with-temp-dir
   (let ((file (expand-file-name "bad-tool.el" temp-dir)))
     (with-temp-file file
       (insert ";;; chat-tool: bad-tool\n")
       (insert ";;; name: Bad Tool\n")
       (insert ";;; description: Bad tool\n")
       (insert ";;; language: elisp\n")
       (insert ";;; parameters: not-json\n")
       (insert ";;; permissions: {}\n\n"))
     (should-error (chat-tool-forge--load-from-file file)))))

(ert-deftest chat-tool-forge-persists-capability-transition-fields ()
  "A stateful tool keeps its exact snapshot transition declaration on reload."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge-directory temp-dir)
         (chat-tool-forge--registry (make-hash-table :test 'eq)))
     (chat-tool-forge-register
      (make-chat-forged-tool
       :id 'stateful-tool
       :name "Stateful Tool"
       :language 'elisp
       :source-code "(lambda () t)"
       :owner 'test
       :sensitivity 'project
       :effects '(state)
       :idempotency 'idempotent
       :capability-fields '(toolMenuVersion toolSchemas plan)
       :is-active t))
     (chat-tool-forge-unload 'stateful-tool)
     (chat-tool-forge-load-all)
     (let ((tool (chat-tool-forge-get 'stateful-tool)))
       (should tool)
       (should (eq 'idempotent (chat-forged-tool-idempotency tool)))
       (should (equal '(toolMenuVersion toolSchemas plan)
                      (chat-forged-tool-capability-fields tool)))))))

(ert-deftest chat-tool-forge-unload-removes-tool ()
  "Test unloading a tool removes it from registry."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge-directory temp-dir))
     (let ((tool (make-chat-forged-tool
                 :id 'temp-tool
                 :name "Temp"
                 :language 'elisp
                 :owner 'test :sensitivity 'project :effects '(read)
                 :source-code "(lambda () t)")))
       (chat-tool-forge-register tool)
       (should (chat-tool-forge-get 'temp-tool))
       (chat-tool-forge-unload 'temp-tool)
       (should-not (chat-tool-forge-get 'temp-tool))))))

;; ------------------------------------------------------------------
;; Tool Execution
;; ------------------------------------------------------------------

(ert-deftest chat-tool-forge-execute-elisp-tool ()
  "Test executing an Emacs Lisp tool."
  ;; Test the execution path directly
  (let* ((func (lambda (a b) (+ a b)))
         (tool (make-chat-forged-tool
                :id 'test-add
                :name "Test Add"
                :language 'elisp
                :compiled-function func
                :is-active t
                :usage-count 0)))
    ;; Register without saving to avoid temp dir issues
    (puthash 'test-add tool chat-tool-forge--registry)
    ;; Execute
    (let ((result (chat-tool-forge-execute 'test-add '(1 2))))
      (should (= result 3))
      (should (= (chat-forged-tool-usage-count tool) 1)))
    ;; Cleanup
    (remhash 'test-add chat-tool-forge--registry)))

(ert-deftest chat-tool-forge-counts-a-tool-that-never-said-where-to-start ()
  "A tool built without a counter still runs, and still counts.

Every registration site in the tree writes `:usage-count 0', which is a
default living in twenty places instead of one.  The cost of that showed up
where it always does: a tool constructed without it registers cleanly and
then dies on execution, incrementing nil, so the failure lands a layer away
from the omission and reads as the tool being broken."
  (let ((tool (make-chat-forged-tool
               :id 'test-uncounted
               :name "Test Uncounted"
               :language 'elisp
               :compiled-function (lambda (&rest _) "ran")
               :is-active t)))
    (should (= (chat-forged-tool-usage-count tool) 0))
    (puthash 'test-uncounted tool chat-tool-forge--registry)
    (unwind-protect
        (progn
          (should (equal (chat-tool-forge-execute 'test-uncounted nil) "ran"))
          (should (= (chat-forged-tool-usage-count tool) 1)))
      (remhash 'test-uncounted chat-tool-forge--registry))))

(ert-deftest chat-tool-forge-compile-rejects-non-lambda-form ()
  "Test tool compilation rejects forms other than a single lambda."
  (let ((tool (make-chat-forged-tool
               :id 'bad-tool
               :name "Bad Tool"
               :language 'elisp
               :source-code "(progn (message \"side effect\") (lambda () t))")))
    (should-error (chat-tool-forge--compile-elisp tool))))

(ert-deftest chat-tool-forge-compile-rejects-multiple-top-level-forms ()
  "Test tool compilation rejects multiple top level forms."
  (let ((tool (make-chat-forged-tool
               :id 'bad-tool
               :name "Bad Tool"
               :language 'elisp
               :source-code "(lambda () t)\n(lambda () nil)")))
    (should-error (chat-tool-forge--compile-elisp tool))))

;; ------------------------------------------------------------------
;; Tool Discovery
;; ------------------------------------------------------------------

(ert-deftest chat-tool-forge-list-returns-tools ()
  "Test listing registered tools."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge-directory temp-dir)
         (tool-a (make-chat-forged-tool
                 :id 'tool-a :name "A" :language 'elisp
                 :owner 'test :sensitivity 'project :effects '(read)
                 :source-code "(lambda () t)"))
         (tool-b (make-chat-forged-tool
                 :id 'tool-b :name "B" :language 'elisp
                 :owner 'test :sensitivity 'project :effects '(read)
                 :source-code "(lambda () t)")))
     (chat-tool-forge-register tool-a)
     (chat-tool-forge-register tool-b)
     (let ((tools (chat-tool-forge-list)))
       (should (>= (length tools) 2))
       (should (cl-find 'tool-a tools :key #'chat-forged-tool-id))
       (should (cl-find 'tool-b tools :key #'chat-forged-tool-id))))))

(ert-deftest chat-tool-forge-load-all-skips-an-obsolete-artifact ()
  "A saved tool from an older format is reported with a remedy, not guessed at.

The valid file is written by this version rather than by hand, so the test cannot
drift away from the format the program actually persists."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge-directory temp-dir)
         (chat-tool-forge--registry (make-hash-table :test 'eq))
         (reported nil))
     (chat-tool-forge-register
      (make-chat-forged-tool
       :id 'current-tool :name "Current Tool"
       :description "Written by this version"
       :language 'elisp :source-code "(lambda (text) text)"
       :owner 'test :sensitivity 'project :effects '(read)
       :is-active t))
     (chat-tool-forge-unload 'current-tool)
     (with-temp-file (expand-file-name "obsolete.el" chat-tool-forge-directory)
       (insert ";;; chat-tool: obsolete-tool\n"
               ";;; name: Obsolete Tool\n"
               ";;; description: Written by an older version\n"
               ";;; language: elisp\n"
               ";;; version: 1.0.0\n"
               ";;; parameters: []\n"
               ";;; permissions: {}\n"
               "\n"
               "(lambda (text) text)\n"))
     (cl-letf (((symbol-function 'message)
                (lambda (format-string &rest args)
                  (push (apply #'format format-string args) reported))))
       (chat-tool-forge-load-all))
     (should (chat-tool-forge-get 'current-tool))
     (should-not (chat-tool-forge-get 'obsolete-tool))
     (let ((note (seq-find (lambda (line)
                             (string-match-p "obsolete" line))
                           reported)))
       (should note)
       (should (string-match-p "obsolete.el" note))
       (should (string-match-p "Expected forged tool header field" note))
       (should (string-match-p "forge it again or delete the file" note))
       (should-not (string-match-p "(error " note))))))

(provide 'test-chat-tool-forge)
;;; test-chat-tool-forge.el ends here
