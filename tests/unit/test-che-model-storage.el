;;; test-che-model-storage.el --- Native model state publication -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-model-selection)

(defun che-model-storage-test--settle (handle)
  "Await the native HANDLE only in the batch harness."
  (should (che-session-store-handle-p handle))
  (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
  (should (che-session-store-handle-committed-p handle)))

(ert-deftest che-model-storage-delayed-prepare-is-detached-and-responsive ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-writer--worker-file
           (che-test-writer-wrapper
            temp-dir
            '(advice-add 'che-session-writer-worker--atomic :before
              (lambda (file _bytes)
                (when (and (stringp file) (string-suffix-p ".jsonl" file))
                  (sleep-for 0.25))))))
          (session (che-session-create "model ACK" 'kimi))
          (target (che-model-selection-target 'deepseek))
          (expected (copy-che-model-target target))
          confirmed (ticks 0)
          (timer (run-at-time 0.01 0.01 (lambda () (cl-incf ticks)))))
     (unwind-protect
         (let ((handle (che-model-selection-prepare
                        session target nil (lambda (value) (setq confirmed value)))))
           (should-not confirmed)
           (should-not (che-model-selection-dirty-p session))
           (setf (che-model-target-model target) "mutated after submission")
           (che-model-storage-test--settle handle)
           (should (> ticks 3))
           (should (che-model-selection-target-equal-p expected confirmed))
           (should (che-model-selection-target-equal-p
                    expected (che-model-selection-prepared session)))
           (should (eq 'kimi (che-session-model-id session))))
       (cancel-timer timer)))))

(ert-deftest che-model-storage-queued-late-activation-preserves-newer-operation ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "model order" 'kimi))
          (target (che-model-selection-target 'deepseek))
          older newer (old-callbacks 0) consumed)
     (let ((first (che-model-selection-request
                   session target 'command (lambda (value) (setq older value)))))
       (should-not (che-model-selection-pending session))
       ;; Obtain only the staged operation identity for the deliberate late
       ;; event. It is not authority to schedule a transport.
       (let* ((store (che-session-storage session))
              (source (plist-get (che-session-store-candidate-sealed
                                 (che-session--owned-predecessor store)) :session))
              (old-id (alist-get 'id (che-model-selection-pending source)))
              (second (che-model-selection-request
                       session target 'command (lambda (value) (setq newer value))))
              (late (che-model-selection-activate
                     session target old-id
                     (lambda (value) (setq consumed value) (cl-incf old-callbacks)))))
         (che-model-storage-test--settle first)
         (che-model-storage-test--settle second)
         (che-model-storage-test--settle late)
         (should (= old-callbacks 1))
         (should-not consumed)
         (should-not (equal (alist-get 'id older) (alist-get 'id newer)))
         (should (equal newer (che-model-selection-pending session)))
         (che-model-storage-test--settle
          (che-model-selection-activate session target (alist-get 'id newer)
                                        (lambda (value) (setq consumed value))))
         (should (equal newer consumed))
         (should-not (che-model-selection-pending session))
         (should-not (che-model-selection-dirty-p session)))))))

(ert-deftest che-model-storage-unchanged-preparation-does-not-replay ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "model noop" 'kimi))
          (target (che-model-selection-target 'deepseek))
          (callbacks 0))
     (che-model-storage-test--settle (che-model-selection-prepare session target))
     (let ((revision (che-session-committed-revision session)))
       (should-not (che-model-selection-prepare
                    session target nil (lambda (_) (cl-incf callbacks))))
       (should (= revision (che-session-committed-revision session)))
       (should (zerop callbacks))))))

(ert-deftest che-model-storage-write-failure-publishes-no-active-or-pending-target ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-writer--worker-file
           (che-test-writer-wrapper
            temp-dir
            '(advice-add 'che-session-writer-worker--atomic :before
              (lambda (file _bytes)
                (when (and (stringp file) (string-suffix-p ".jsonl" file))
                  (error "fixture model journal failure"))))))
          (session (che-session-create "model failure" 'kimi))
          (target (che-model-selection-target 'deepseek))
          (callbacks 0)
          (handle (che-model-selection-request
                   session target 'command (lambda (_) (cl-incf callbacks)))))
     (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
     (should-not (che-session-store-handle-committed-p handle))
     (should (zerop callbacks))
     (should-not (che-model-selection-pending session))
     (should-not (che-model-selection-dirty-p session))
     (should (eq 'kimi (che-session-model-id session))))))

(ert-deftest che-model-storage-live-drift-refuses-publication ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "model CAS" 'kimi))
          (target (che-model-selection-target 'deepseek))
          (callbacks 0)
          (handle (che-model-selection-activate
                   session target nil (lambda (_) (cl-incf callbacks)))))
     (setf (che-session-name session) "later live change")
     (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
     ;; Disk commit succeeded, but live publication CAS failed. The reason
     ;; closes downstream authority even though the commit is durable.
     (should (che-session-store-handle-committed-p handle))
     (should (che-session-store-handle-reason handle))
     (should (zerop callbacks))
     (should (eq 'kimi (che-session-model-id session)))
     (should (equal "later live change" (che-session-name session))))))

(ert-deftest che-model-storage-provider-activation-appends-with-immutable-header ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "immutable" 'kimi))
          (target (che-model-selection-target 'deepseek))
          (file (che-session--file-name (che-session-id session))))
     (che-model-storage-test--settle (che-model-selection-request session target 'command))
     (let ((before (che-test-store-read file))
           (header (che-session--header-entry session)))
       (che-model-storage-test--settle (che-model-selection-activate session target))
       (should (equal '(type id createdAt) (mapcar #'car header)))
       (should (equal header (che-session--header-entry session)))
       (should (string-prefix-p before (che-test-store-read file)))
       (should (eq 'deepseek (che-session-model-id session)))
       (che-test-close-owned-session-writers (list temp-dir))
       (let ((reloaded (che-session-load (che-session-id session))))
         (should (eq 'deepseek (che-session-model-id reloaded)))
         (should (equal (che-model-target-model target) (che-session-model-name reloaded)))
         (should-not (che-model-selection-pending reloaded)))))))

(ert-deftest che-model-storage-native-worker-refuses-mutable-header-fields ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "mutable header" 'kimi))
          (writer (che-session-writer-open (che-session-id session) temp-dir))
          (header (append (che-session--header-entry session) '((modelId . "kimi"))))
          (before (che-test-store-read (che-session--file-name (che-session-id session))))
          outcome)
     (unwind-protect
         (progn
           (che-session-writer-submit
            writer 'replace-jsonl
            (concat (json-encode header) "\n"
                    (json-encode (che-session--state-entry session)) "\n")
            (lambda (result) (setq outcome result)))
           (che-test-writer-wait (lambda () outcome))
           (should-not (eq 'committed (plist-get outcome :status)))
           (should (equal before (che-test-store-read
                                  (che-session--file-name (che-session-id session))))))
       (che-test-writer-close writer)))))

(ert-deftest che-model-storage-unchanged-activation-does-not-traverse-history ()
  "An already active target must not copy or serialize the transcript."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "cheap no-op" 'kimi))
          (target (che-model-selection-target 'deepseek)))
     (che-model-storage-test--settle
      (che-session-append-messages-async
       session (list (make-che-message :id "retained" :role :user
                                      :content "hello" :timestamp (current-time)
                                      :raw-response (make-string 65536 ?x)))))
     (che-model-storage-test--settle (che-model-selection-activate session target))
     (let ((revision (che-session-committed-revision session)))
       (cl-letf (((symbol-function 'che-message--serialize)
                  (lambda (&rest _) (error "No-op serialized history")))
                 ((symbol-function 'che-session--detached-session)
                  (lambda (&rest _) (error "No-op cloned Session history")))
                 ((symbol-function 'che-session--view-bytes)
                  (lambda (&rest _) (error "No-op encoded full journal"))))
         (should-not (che-model-selection-activate session target)))
       (should (= revision (che-session-committed-revision session)))))))

(ert-deftest che-model-storage-changed-target-still-checks-live-history ()
  "The cheap no-op path must not weaken changed-target publication checks."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "history CAS" 'kimi))
          (target (che-model-selection-target 'deepseek))
          (callbacks 0))
     (che-model-storage-test--settle
      (che-session-append-messages-async
       session (list (make-che-message :id "earlier" :role :user
                                      :content "original" :timestamp (current-time)))))
     (che-session-metadata-set session 'unrelated '("retained"))
     (let ((handle (che-model-selection-activate
                    session target nil (lambda (_) (cl-incf callbacks)))))
       (setf (che-message-content (car (che-session-messages session))) "later edit")
       (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
       (should (che-session-store-handle-committed-p handle))
       (should (che-session-store-handle-reason handle))
       (should (zerop callbacks))
       (should (eq 'kimi (che-session-model-id session)))
       (should (equal '("retained") (che-session-metadata-get session 'unrelated)))
       (should (equal "later edit" (che-message-content
                                   (car (che-session-messages session)))))))))

(ert-deftest che-model-storage-sliced-publication-refuses-late-string-mutation ()
  "A mutation after private byte comparison cannot escape final live validation."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "late bytes" 'kimi))
          (store (che-session-storage session))
          (target (che-model-selection-target 'deepseek))
          (callbacks 0) mutated)
     (che-model-storage-test--settle
      (che-session-append-messages-async
       session (list (make-che-message :id "live-string" :role :user
                                      :content (copy-sequence "original")
                                      :timestamp (current-time)))))
     (let ((advance (symbol-function 'che-session-publication-json-step)))
       (cl-letf (((symbol-function 'che-session-publication-json-step)
                  (lambda (&rest args)
                    (let ((result (apply advance args)))
                      (when (and (eq result 'equal) (not mutated))
                        (setq mutated t)
                        (aset (che-message-content (car (che-session-messages session))) 0 ?X))
                      result))))
         (let ((handle (che-model-selection-activate
                        session target nil (lambda (_) (cl-incf callbacks)))))
           (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
           (should mutated)
           (should (che-session-store-handle-committed-p handle))
           (should-not (che-session-store-handle-published-p handle))
           (should (che-session-store-frozen-p store))
           (should (zerop callbacks))
           (should (eq 'kimi (che-session-model-id session)))))))))

(ert-deftest che-model-storage-publication-cancels-owned-capture ()
  "Cancelling after ACK revokes the verifier without adopting model state."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "cancel verifier" 'kimi))
          (store (che-session-storage session))
          (target (che-model-selection-target 'deepseek))
          (callbacks 0) capture cleanup)
     (let ((create (symbol-function 'che-session-publication-capture-create)))
       (cl-letf (((symbol-function 'che-session-publication-capture-create)
                  (lambda (source) (setq capture (funcall create source)))))
         (let ((handle (che-model-selection-activate
                        session target nil (lambda (_) (cl-incf callbacks)))))
           (che-test-store-wait (lambda () capture))
           (setq cleanup (che-session-store-publication-cancel store))
           (should (functionp cleanup))
           (che-session-store-cancel store handle)
           (should (che-session-publication-capture-closed capture))
           (funcall cleanup)
           (should (che-session-store-handle-done-p handle))
           (should (che-session-store-handle-committed-p handle))
           (should-not (che-session-store-handle-published-p handle))
           (should (zerop callbacks))
           (should (eq 'kimi (che-session-model-id session)))))))))

(ert-deftest che-model-storage-sliced-publication-refuses-late-format-drift ()
  "Formatting-environment drift during comparison is not a verified live view."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "late format" 'kimi))
          (target (che-model-selection-target 'deepseek))
          (advance (symbol-function 'che-session-publication-json-step))
          (environment (symbol-function 'che-session-publication-view--environment))
          (callbacks 0) drift live-environment-observed)
     (cl-letf (((symbol-function 'che-session-publication-json-step)
                (lambda (&rest args)
                  (let ((result (apply advance args)))
                    (when (and (eq result 'equal) live-environment-observed) (setq drift t)) result)))
               ((symbol-function 'che-session-publication-view--environment)
                (lambda () (setq live-environment-observed t)
                  (if drift '("changed") (funcall environment)))))
       (let ((handle (che-model-selection-activate
                      session target nil (lambda (_) (cl-incf callbacks)))))
         (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
         (should drift)
         (should (che-session-store-handle-committed-p handle))
         (should-not (che-session-store-handle-published-p handle))
         (should (zerop callbacks))
         (should (eq 'kimi (che-session-model-id session))))))))

(provide 'test-che-model-storage)

(ert-deftest che-model-storage-changed-preparation-returns-before-json-and-matches-native-baseline ()
  (che-test-with-temp-dir
   (let* ((session (che-session-create "bounded model preparation" 'kimi))
          (content (concat (apply #'string (number-sequence 0 255)) "中文😀\n\"\\"))
          (target (che-model-selection-target 'deepseek))
          handle expected baseline observed (before-return t)
          (view-bytes (symbol-function 'che-session--view-bytes))
          (entries-bytes (symbol-function 'che-session--entries-bytes))
          (live-check (symbol-function 'che-session-publication-check-create)))
     (setf (che-session-messages session)
           (list (make-che-message :id "preparation-history" :role :assistant
                                   :content content :timestamp (current-time))))
     (che-model-storage-test--settle (che-session-save-async session))
     (setq baseline (encode-coding-string
                     (che-session--view-bytes (che-session--logical-view session)) 'utf-8-unix))
     (let ((before (che-test-store-read (che-session--file-name (che-session-id session)))))
       (cl-letf (((symbol-function 'che-session--view-bytes)
                  (lambda (&rest args)
                    (when before-return (error "Changed preparation encoded full view before handle"))
                    (apply view-bytes args)))
                 ((symbol-function 'che-session--entries-bytes)
                  (lambda (&rest args)
                    (when before-return (error "Changed preparation encoded entries before handle"))
                    (apply entries-bytes args)))
                 ((symbol-function 'che-session-publication-check-create)
                  (lambda (source bytes)
                    (setq observed bytes)
                    (funcall live-check source bytes))))
         (setq handle (che-model-selection-prepare session target)
               before-return nil)
         (let* ((store (che-session-storage session))
                (sealed (che-session-store-candidate-sealed
                         (che-session-store--pending-candidate store handle))))
           (setq expected (concat before (funcall entries-bytes (plist-get sealed :entries)))))
         (che-model-storage-test--settle handle)
         (should (che-session-store-handle-published-p handle))
         (should (equal baseline observed))
         (should (equal expected
                        (che-test-store-read (che-session--file-name (che-session-id session))))))))))

(ert-deftest che-model-storage-preparation-composition-conflict-refuses-before-write ()
  (che-test-with-temp-dir
   (let* ((session (che-session-create "pre-write conflict" 'kimi))
          (target (che-model-selection-target 'deepseek)) (effects 0))
     (setf (che-session-messages session)
           (list (make-che-message :id "conflict-history" :role :assistant
                                   :content (copy-sequence "old history") :timestamp (current-time))))
     (che-model-storage-test--settle (che-session-save-async session))
     (let* ((store (che-session-storage session))
            (file (che-session--file-name (che-session-id session)))
            (before (che-test-store-read file)))
       (aset (che-message-content (car (che-session-messages session))) 0 ?X)
       (let ((handle (che-model-selection-prepare session target nil
                      (lambda (&rest _) (cl-incf effects)))))
         (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
         (should (eq 'refused (che-session-store-handle-status handle)))
         (should-not (che-session-store-handle-revision-committed handle))
         (should-not (che-session-store-handle-published-p handle))
         (should (= effects 0))
         (should (= 1 (che-session-store-revision store)))
         (should (equal before (che-test-store-read file))))))))

(ert-deftest che-model-storage-cancels-real-preparation-reservation ()
  (che-test-with-temp-dir
   (let* ((session (che-session-create "cancel model preparation" 'kimi))
          (target (che-model-selection-target 'deepseek))
          (store (che-session-storage session)) (effects 0)
          (first (che-model-selection-request session target 'command
                  (lambda (&rest _) (cl-incf effects))))
          (second (che-model-selection-request session target 'command
                   (lambda (&rest _) (cl-incf effects)))))
     (should (= 2 (plist-get (che-session-store-inspect store) :preparation-pending)))
     (che-session-store-cancel store first)
     (should (eq 'cancelled (che-session-store-handle-status first)))
     (should (eq 'cancelled (che-session-store-handle-status second)))
     (should (= effects 0))
     (should (= 0 (che-session-store-revision store)))
     (should-not (che-model-selection-pending session)))))

(ert-deftest che-model-storage-prepared-foreign-identity-refuses-before-write ()
  (che-test-with-temp-dir
   (let* ((session (che-session-create "prepared identity" 'kimi))
          (store (che-session-storage session))
          (seal (che-session--seal-candidate session 'replace-jsonl nil nil t))
          (effects 0)
          (handle (che-session--commit-seal
                   store seal (lambda (&rest _) (cl-incf effects)) nil nil
                   (lambda (owned _intent done)
                     (let ((bytes (encode-coding-string
                                   (che-session--view-bytes (plist-get owned :view)) 'utf-8-unix)))
                       (setf (plist-get owned :session-id) "foreign-prepared-owner"
                             (plist-get owned :digest) (secure-hash 'sha256 bytes))
                       (funcall done owned bytes nil)) nil))))
     (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
     (should (eq 'refused (che-session-store-handle-status handle)))
     (should-not (che-session-store-handle-revision-committed handle))
     (should-not (che-session-store-handle-published-p handle))
     (should (= 0 (che-session-store-revision store)))
     (should (= effects 0)))))
