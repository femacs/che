;;; test-che-session-state-delta.el --- Incremental state regression -*- lexical-binding: t -*-
(require 'che-session)

(defun che-test-delta-raw (record)
  (json-parse-string (json-encode record) :object-type 'hash-table
                     :array-type 'array :null-object nil :false-object :json-false))

(ert-deftest che-session-state-delta-preserves-order-null-and-removal ()
  (let* ((session (make-che-session :id "delta-fixture" :name "delta" :model-id 'gpt-4o
                                    :metadata '((keep . "unchanged") (removed . "old") (nil-value))))
         (previous (che-session--stamp-storage-revision (che-session--state-entry session) 1)))
    (setf (che-session-metadata session) '((added . "new") (nil-value) (keep . "unchanged")))
    (let* ((current (che-session--stamp-storage-revision (che-session--state-entry session) 2))
           (seal (list :kind 'append-jsonl :predecessor-view (list :state previous)
                       :entries (list current)))
           (delta (car (che-session--journal-entries seal)))
           (expanded (che-session--expand-state-delta (che-test-delta-raw delta)
                                                       (che-test-delta-raw previous))))
      (should (equal (json-encode expanded) (json-encode (che-test-delta-raw current))))
      (should-not (gethash "removed" (gethash "metadata" expanded)))
      (should (equal (gethash "metadataOrder" (che-test-delta-raw delta))
                     ["sessionStoreContext" "added" "nil-value" "keep"])))))

(ert-deftest che-session-state-delta-refuses-invalid-predecessor-and-partitions ()
  (let* ((session (make-che-session :id "delta-fixture" :name "delta" :model-id 'gpt-4o
                                    :metadata '((keep . "same"))))
         (old (che-session--stamp-storage-revision (che-session--state-entry session) 1))
         (next (che-session--stamp-storage-revision (che-session--state-entry session) 2))
         (delta (che-test-delta-raw
                 (car (che-session--journal-entries
                       (list :kind 'append-jsonl :predecessor-view (list :state old)
                             :entries (list next))))))
         (previous (che-test-delta-raw old)))
    (should-error (che-session--expand-state-delta delta nil))
    (dolist (mutation (list (lambda (raw) (puthash "baseRevision" 0 raw))
                           (lambda (raw) (puthash "extra" t raw))
                           (lambda (raw) (puthash "metadataReuse" ["missing"] raw))
                           (lambda (raw) (puthash "metadataReuse" ["keep" "keep"] raw))
                           (lambda (raw) (puthash "metadataOrder" ["keep" "keep"] raw))
                           (lambda (raw) (puthash "metadataOrder" [] raw))
                           (lambda (raw) (puthash "metadataReuse" ["sessionStoreContext"] raw))))
      (let ((bad (copy-hash-table delta)))
        (funcall mutation bad)
        (should-error (che-session--expand-state-delta bad previous))))))

(ert-deftest che-session-state-delta-native-write-growth-and-cold-restore ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "delta-growth" 'gpt-4o))
           ;; Representative large metadata, with strings below reader quotas.
           (body (make-vector 1800 (make-string 1024 ?x)))
           (file (che-session--file-name (che-session-id session)))
           (root (file-name-as-directory che-session-directory))
           (store (che-session-storage session))
           (context '(:run-id "delta-run"))
           (baseline-bytes 0) checkpoint total outcome adopted)
      (unwind-protect
          (progn
            (setf (che-session-metadata session)
                  (list (cons 'runInterventions
                              (vector (list (cons 'revision 0)
                                            (cons 'executionContext
                                                  (list (cons 'messages body) (cons 'phase "waiting"))))))))
            (dotimes (index 5)
              (let ((candidate (che-session--detached-session session)))
                (setcdr (assq 'revision (aref (alist-get 'runInterventions (che-session-metadata candidate)) 0)) index)
                (cl-incf baseline-bytes
                         (string-bytes (concat (json-encode
                                                (che-session--stamp-storage-revision
                                                 (che-session--storage-state-entry candidate context) (1+ index))) "\n"))))
              (let ((handle (if (= index 0) (che-session-save-async session nil context)
                              (che-session-set-metadata-async
                               session 'runInterventions
                               (vector (list (cons 'revision index)
                                             (cons 'executionContext
                                                   (list (cons 'messages body) (cons 'phase "working")))))))))
                (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
                (should (che-session-store-handle-committed-p handle)))
              (when (= index 0) (setq checkpoint (che-test-store-file-size file))))
            (setq total (che-test-store-file-size file))
            (should (< (- total checkpoint) 16384))
            (should (< total (* baseline-bytes 0.21)))
            (che-test-store-close store)
            (setq store nil)
            (setq outcome (che-test-store-admit
                           (che-session-id session) root
                           (list :revision 5 :digest (che-test-store-file-digest file)
                                 :bytes total :run-id "delta-run" :profile nil))
                  adopted (car outcome))
            (should (eq (plist-get (cdr outcome) :status) 'complete))
            (let* ((construction (plist-get (cdr outcome) :construction))
                   (restored (plist-get construction :session)))
              (should (che-session-p restored))
              (let ((run (aref (alist-get 'runInterventions (che-session-metadata restored)) 0)))
                (should (= (alist-get 'revision run) 4))
                (should (equal (alist-get 'phase (alist-get 'executionContext run)) "working"))
                (should (equal (alist-get 'messages (alist-get 'executionContext run)) body))))
            (message "STATE-DELTA-MEASURE full-state-baseline=%d checkpoint=%d total=%d append=%d"
                     baseline-bytes checkpoint total (- total checkpoint)))
        (che-test-store-close adopted)
        (che-test-store-close store))))))

(ert-deftest che-session-state-delta-nested-patch-null-removal-and-array-growth ()
  (let* ((old '((a . [((keep) (remove . "x") (change . 1))]) (gone . "old")))
         (next '((a . [((keep) (change . 2) (added . :json-false)) "new"]) (new)))
         (patch (che-test-delta-raw (che-session-delta-build next old)))
         (previous (che-test-delta-raw old))
         (bytes (json-encode previous)))
    (should (equal (json-encode (che-session-delta-expand patch previous))
                   (json-encode (che-test-delta-raw next))))
    (should (equal bytes (json-encode previous)))
    (should-error (che-session-delta-expand patch nil))
    (let ((bad (copy-hash-table patch)))
      (puthash "extra" t bad)
      (should-error (che-session-delta-expand bad previous)))
    (dolist (bad '(((kind . "reuse") (value . nil))
                   ((kind . "object") (members . [((name . "x") (patch . ((kind . "reuse"))))]))
                   ((kind . "object") (members . [((name . "a") (patch . ((kind . "reuse"))))
                                                   ((name . "a") (patch . ((kind . "reuse"))))]))
                   ((kind . "array") (items . [((kind . "reuse"))]))))
      (should-error (che-session-delta-expand (che-test-delta-raw bad) previous)))
    (should-error (che-session-delta-expand (che-test-delta-raw '((kind . "reuse"))) :absent))
    (should-error (che-session-delta-expand (che-test-delta-raw '((kind . "reuse"))) previous 65))))

(ert-deftest che-session-state-delta-detached-json-objects-collapse-to-reuse ()
  "Detached hash objects compare by ordered JSON content, not Lisp identity."
  (let* ((fixture '((body . [((id . "one") (result . "same"))
                            ((id . "two") (result . :json-false))])
                   (null)))
         (old (che-test-delta-raw fixture))
         (next (che-test-delta-raw fixture)))
    (should-not (equal old next))
    (should (equal (che-session-delta-build next old) '((kind . "reuse"))))
    (let ((changed (che-test-delta-raw fixture)))
      (puthash "result" "changed" (aref (gethash "body" changed) 1))
      (let ((patch (che-test-delta-raw (che-session-delta-build changed old))))
        (should (equal (json-encode (che-session-delta-expand patch old))
                       (json-encode changed)))
        (should (equal (gethash "result" (aref (gethash "body" old) 1)) :json-false))))
    (dolist (fixture '(((null) (body . [((id . "one") (result . "same"))
                                       ((id . "two") (result . :json-false))]))
                       ((body . [((id . "one") (result . "same"))]))))
      (let* ((next (che-test-delta-raw fixture))
             (patch (che-session-delta-build next old)))
        (should-not (equal patch '((kind . "reuse"))))
        (should (equal (json-encode (che-session-delta-expand (che-test-delta-raw patch) old))
                       (json-encode next)))))))

(ert-deftest che-session-state-delta-cloned-object-tail-has-bounded-patch ()
  "Appending one result does not repeat unchanged detached object members."
  (let* ((rows (cl-loop for index below 100
                        collect (list (cons 'id index)
                                      (cons 'output (make-string 1024 ?x))
                                      (cons 'status "done"))))
         (old (che-test-delta-raw (list (cons 'rows (vconcat rows)))))
         (next (che-test-delta-raw
                (list (cons 'rows (vconcat (append rows '(((id . 100) (output . "new")))))))))
         (patch (che-session-delta-build next old))
         (wire (json-encode patch)))
    (should (< (string-bytes wire) 3000))
    (should (equal (json-encode (che-session-delta-expand (che-test-delta-raw patch) old))
                   (json-encode next)))
    (message "DETACHED-OBJECT-DELTA full=%d patch=%d"
             (string-bytes (json-encode next)) (string-bytes wire))))

(provide 'test-che-session-state-delta)
