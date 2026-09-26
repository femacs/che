;;; che-eval-scenarios.el --- Built-in runtime evaluations -*- lexical-binding: t; -*-

;;; Commentary:

;; Deterministic, offline scenarios that exercise runtime contracts rather
;; than provider wording.

;;; Code:

(require 'cl-lib)
(require 'che-eval)
(require 'che-edit)
(require 'che-approval-guard)
(require 'che-checkpoint)
(require 'che-context-resident)
(require 'che-model-runtime)
(require 'che-process-plan)

(defun che-eval-scenario--file-text (file)
  "Return FILE contents."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun che-eval-scenario-editing (_fixture)
  "Exercise reversible file editing."
  (let* ((root (make-temp-file "che-eval-edit-" t))
         (file (expand-file-name "sample.txt" root))
         (che-files-allowed-directories (list root))
         (che-edit-backup-directory (expand-file-name "backups/" root))
         (che-edit--history nil)
         changed restored)
    (unwind-protect
        (progn
          (with-temp-file file (insert "alpha\n"))
          (che-edit-apply-patch file "alpha" "beta")
          (setq changed (equal "beta\n"
                               (che-eval-scenario--file-text file)))
          (let ((edit (che-edit-get-last)))
            (when edit (che-edit-undo edit)))
          (setq restored (equal "alpha\n"
                                (che-eval-scenario--file-text file)))
          (list (che-eval-check "patch-applied" changed t changed)
                (che-eval-check "backup-restored" restored t restored)))
      (when (file-directory-p root)
        (delete-directory root t)))))

(defun che-eval-scenario-guard (_fixture)
  "Exercise the deterministic Guard floor."
  (let* ((env (che-approval-guard--environment nil))
         (arguments
          (lambda (argv)
            `(("__normalized_plan"
               . ,(che-process-plan-normalize
                   `((operation . "process_run")
                     (executable . "/usr/bin/git")
                     (argv . ,argv)
                     (directory . ,default-directory)
                     (environmentKeys . ("PATH"))
                     (timeoutMs . 3000)
                     (reads . ("."))
                     (writes . ())))))))
         (force-reason
          (che-approval-guard-never-allow-p
           'process_run
           (funcall arguments
                    '("push" "--force-with-lease" "origin" "master"))
           env))
         (read-reason
          (che-approval-guard-never-allow-p
           'process_run (funcall arguments '("log" "-3" "--oneline")) env)))
    (list
     (che-eval-check "history-rewrite-refused"
                      (stringp force-reason) "refusal reason"
                      (if force-reason "refused" "not-refused"))
     (che-eval-check "read-command-outside-floor"
                      (null read-reason) "not refused"
                      (if read-reason "refused" "not-refused")))))

(defun che-eval-scenario-recovery (_fixture)
  "Exercise the owned-state drift predicate used by rollback."
  (let ((entry (che-checkpoint-file-create
                :path "owned.txt" :status 'owned
                :post-kind 'file :post-digest "digest-after")))
    (list
     (che-eval-check
      "owned-post-state-matches"
      (che-checkpoint--current-matches-post-p
       entry '(:kind file :digest "digest-after"))
      t t)
     (che-eval-check
      "external-drift-detected"
      (not (che-checkpoint--current-matches-post-p
            entry '(:kind file :digest "external")))
      t t)
     (che-eval-check
      "kind-change-detected"
      (not (che-checkpoint--current-matches-post-p
            entry '(:kind missing :digest nil)))
      t t))))

(defun che-eval-scenario-compaction (_fixture)
  "Exercise protected instruction cap ordering."
  (let* ((middle (mapconcat #'identity (make-list 40 "overflow") " "))
         (resident (format "keep\n\n%s\n\ntail" middle))
         (result (che-context-resident-apply-cap resident 1))
         (kept (plist-get result :resident))
         (demoted (plist-get result :demoted)))
    (list
     (che-eval-check "first-block-remains"
                      (equal kept "keep") "keep" kept)
     (che-eval-check "overflow-is-demoted"
                      (and demoted (string-match-p "overflow" demoted))
                      t (and demoted t))
     (che-eval-check "tail-does-not-jump-the-overflow"
                      (and demoted (string-match-p "tail" demoted))
                      t (and demoted
                             (string-match-p "tail" demoted)
                             t)))))

(defun che-eval-scenario-provider-protocol (_fixture)
  "Exercise normalized response event ordering and shapes."
  (let (events)
    (che-model-runtime--response-events
     '(:reasoning "reason"
       :content "answer"
       :tool-calls ((:id "call-1" :name "files_read" :arguments "{}"))
       :usage (:input-tokens 5 :output-tokens 3 :total-tokens 8))
     (lambda (type payload)
       (push (cons type payload) events)))
    (setq events (nreverse events))
    (let ((types (mapcar #'car events))
          (tool (cdr (assq 'tool-call-delta events)))
          (usage (cdr (assq 'usage events))))
      (list
       (che-eval-check
        "normalized-event-order"
        (equal types '(reasoning-delta text-delta tool-call-delta usage))
        '(reasoning-delta text-delta tool-call-delta usage) types)
       (che-eval-check "tool-identity-preserved"
                        (equal "call-1" (plist-get tool :id))
                        "call-1" (plist-get tool :id))
       (che-eval-check "usage-total-preserved"
                        (= 8 (plist-get usage :total-tokens))
                        8 (plist-get usage :total-tokens))))))

(defun che-eval-register-built-ins ()
  "Register the deterministic built-in Agent scenarios."
  (dolist
      (scenario
       (list
        (che-eval-scenario-create-record
         :schema-version 1 :id "editing-owned-file" :revision 1
         :category "editing" :description "Reversible direct file edit"
         :fixture-id "editing-basic-v1" :fixture '((search . "alpha"))
         :tags '("offline" "editing")
         :function #'che-eval-scenario-editing)
        (che-eval-scenario-create-record
         :schema-version 1 :id "guard-permanent-floor" :revision 1
         :category "guard" :description "Permanent floor classification"
         :fixture-id "guard-floor-v1" :fixture '((commandClass . "git"))
         :tags '("offline" "guard")
         :function #'che-eval-scenario-guard)
        (che-eval-scenario-create-record
         :schema-version 1 :id "recovery-external-drift" :revision 1
         :category "recovery" :description "Owned post-state comparison"
         :fixture-id "recovery-drift-v1" :fixture '((kind . "file"))
         :tags '("offline" "recovery")
         :function #'che-eval-scenario-recovery)
        (che-eval-scenario-create-record
         :schema-version 1 :id "compaction-resident-order" :revision 1
         :category "compaction" :description "Resident instruction ordering"
         :fixture-id "compaction-resident-v1" :fixture '((cap . 1))
         :tags '("offline" "compaction")
         :function #'che-eval-scenario-compaction)
        (che-eval-scenario-create-record
         :schema-version 1 :id "provider-normalized-events" :revision 1
         :category "provider-protocol"
         :description "Normalized reasoning, text, tool and usage events"
         :fixture-id "provider-events-v1" :fixture '((transport . "fixture"))
         :tags '("offline" "provider-protocol")
         :function #'che-eval-scenario-provider-protocol)))
    (che-eval-register scenario t))
  (che-eval-scenarios))

(che-eval-register-built-ins)

(provide 'che-eval-scenarios)
;;; che-eval-scenarios.el ends here
