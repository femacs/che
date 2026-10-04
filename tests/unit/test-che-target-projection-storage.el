;;; test-che-target-projection-storage.el --- Derived target ownership -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-ui)
(require 'che-code)

(ert-deftest che-target-projection-storage-render-during-publication-retains-source ()
  "A repaint cannot mutate the live Session while another candidate verifies."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Target publication" 'kimi))
          (path (expand-file-name "target.el" temp-dir)) resume)
     (with-temp-file path (insert "target"))
     (che-session-metadata-set session 'code-enabled t)
     (with-temp-buffer
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'che-session-publication-check-create)
                  (lambda (&rest _)
                    (lambda (_value _handle done)
                      (setq resume (lambda () (funcall done 'verified))) nil))))
         (che-session-set-metadata-async session 'fixture-source "Confirmed")
         (che-test-store-wait (lambda () resume))
         (che-ui--track-tool-targets
          `((:type tool-call :tool "files_read" :arguments (("path" . ,path)))))
         (should-not (che-session-metadata-get session 'che-ui-preferred-target-path))
         (should-not (che-code-session-focus-file session))
         (funcall resume))
       (let ((store (che-session-storage session)))
         (che-test-store-wait (lambda () (= 0 (che-session-store-pending store))))
         (should-not (che-session-store-frozen-p store)))
       (should (equal "Confirmed" (che-session-metadata-get session 'fixture-source)))
       (should (equal (file-truename path) (che-code-session-focus-file session)))
       (should (member (file-truename path) (che-code-session-context-files session)))))))

(ert-deftest che-target-projection-storage-newer-paint-supersedes-deferred-target ()
  "An older deferred paint cannot overwrite a newer generation's focus."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Target generation" 'kimi))
          (old-path (expand-file-name "old.el" temp-dir))
          (new-path (expand-file-name "new.el" temp-dir)) resume)
     (with-temp-file old-path (insert "old"))
     (with-temp-file new-path (insert "new"))
     (with-temp-buffer
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'che-session-publication-check-create)
                  (lambda (&rest _)
                    (lambda (_value _handle done)
                      (setq resume (lambda () (funcall done 'verified))) nil))))
         (che-session-set-metadata-async session 'fixture-source "Confirmed")
         (che-test-store-wait (lambda () resume))
         (che-ui--track-tool-targets
          `((:type tool-call :tool "files_read" :arguments (("path" . ,old-path)))))
         (che-ui--track-tool-targets
          `((:type tool-call :tool "files_read" :arguments (("path" . ,new-path)))
            (:type tool-result :tool "files_read")))
         (funcall resume))
       (let ((store (che-session-storage session)))
         (che-test-store-wait (lambda () (= 0 (che-session-store-pending store))))
         (should-not (che-session-store-frozen-p store)))
       (should (equal (file-truename new-path)
                      (che-session-metadata-get session 'che-ui-preferred-target-path)))
       (should-not (member old-path
                           (che-session-metadata-get session 'che-ui-recent-target-paths)))))))

(ert-deftest che-target-projection-storage-queued-waves-compose-code-focus ()
  "Queued paints preserve prior context files while the latest focus wins."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Target chain" 'kimi))
          (old-path (expand-file-name "old.el" temp-dir))
          (new-path (expand-file-name "new.el" temp-dir)))
     (with-temp-file old-path (insert "old"))
     (with-temp-file new-path (insert "new"))
     (che-session-metadata-set session 'code-enabled t)
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui--track-tool-targets
        `((:type tool-call :tool "files_read" :arguments (("path" . ,old-path)))))
       (che-ui--track-tool-targets
        `((:type tool-call :tool "files_read" :arguments (("path" . ,new-path)))
          (:type tool-result :tool "files_read")))
       (should-not (che-code-session-focus-file session))
       (let ((store (che-session-storage session)))
         (che-test-store-wait (lambda () (= 0 (che-session-store-pending store))))
         (should-not (che-session-store-frozen-p store)))
       (should (equal (file-truename new-path) (che-code-session-focus-file session)))
       (should (member (file-truename old-path) (che-code-session-context-files session)))
       (should (member (file-truename new-path) (che-code-session-context-files session)))))))

(ert-deftest che-target-projection-storage-write-failure-publishes-no-hints ()
  "A failed hint write leaves all canonical target/focus fields untouched."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-writer--worker-file
           (che-test-writer-wrapper
            temp-dir
            '(advice-add 'che-session-writer-worker--atomic :before
              (lambda (file _bytes)
                (when (string-suffix-p ".jsonl" file)
                  (error "fixture target projection failure"))))))
          (session (che-session-create "Target failure" 'kimi))
          (path (expand-file-name "target.el" temp-dir)))
     (with-temp-file path (insert "target"))
     (che-session-metadata-set session 'code-enabled t)
     (with-temp-buffer
       (setq-local che--current-session session)
       (let ((handle (che-ui--track-tool-targets
                      `((:type tool-call :tool "files_read"
                         :arguments (("path" . ,path)))))))
         (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
         (should-not (che-session-store-handle-published-p handle)))
       (should-not (che-code-session-focus-file session))
       (should-not (che-code-session-context-files session))
       (should-not (che-session-metadata-get session 'che-ui-preferred-target-path))
       (should-not (che-session-metadata-get session 'che-ui-recent-target-paths))))))

(ert-deftest che-target-projection-storage-switched-buffer-revokes-deferred-paint ()
  "Switching Session identity prevents an old deferred hint from being staged."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Original target" 'kimi))
          (other (make-che-session :id "other-target" :name "Other"))
          (path (expand-file-name "target.el" temp-dir)) resume)
     (with-temp-file path (insert "target"))
     (with-temp-buffer
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'che-session-publication-check-create)
                  (lambda (&rest _)
                    (lambda (_value _handle done)
                      (setq resume (lambda () (funcall done 'verified))) nil))))
         (che-session-set-metadata-async session 'fixture-source "Confirmed")
         (che-test-store-wait (lambda () resume))
         (che-ui--track-tool-targets
          `((:type tool-call :tool "files_read" :arguments (("path" . ,path)))))
         (setq-local che--current-session other)
         (funcall resume))
       (let ((store (che-session-storage session)))
         (che-test-store-wait (lambda () (= 0 (che-session-store-pending store))))
         (should-not (che-session-store-frozen-p store)))
       (should-not (che-session-metadata-get session 'che-ui-preferred-target-path))
       (should-not (che-session-metadata-get other 'che-ui-preferred-target-path))))))

(provide 'test-che-target-projection-storage)
;;; test-che-target-projection-storage.el ends here
