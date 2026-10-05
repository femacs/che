;;; che-session-publication-seal.el --- Owned sealed publication verification -*- lexical-binding: t -*-
;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/
(require 'che-session-publication-capture)
(require 'che-session-publication-json)

(cl-defstruct (che-session-publication-seal (:constructor che-session-publication-seal--create))
  source expected digest predecessor capture predecessor-capture comparison pair pair-purpose timer
  snapshot guard predecessor-guard handoff-timer verified closed used (generation 0))

(defun che-session-publication-seal-create (seal expected)
  "Create one private sealed verifier against exact EXPECTED UTF8 JSONL bytes.
The baseline must already reproduce SEAL's digest at submission. No I/O or
publication authority is granted by this object or its data comparisons."
  (unless (and (stringp expected) (not (multibyte-string-p expected))
               (<= (length expected) (* 64 1024 1024))
               (equal (secure-hash 'sha256 expected) (plist-get seal :digest)))
    (error "Session seal does not reproduce its submission bytes"))
  (che-session-publication-seal--create
   :source seal :expected expected :digest (copy-sequence (plist-get seal :digest))))

(defun che-session-publication-seal--records (view)
  "Borrow VIEW's immutable records only for the private comparison."
  (cons (plist-get view :header)
        (cons (plist-get view :state) (plist-get view :messages))))

(defun che-session-publication-seal--advance (function value pending)
  "Advance at most512 private primitive steps under one soft2ms owner budget.
Stop after a slow step rather than starting another. Encoder backpressure is
unchanged; native allocation/GC can still overrun this soft budget."
  (let ((start (float-time)) (count 0) (outcome pending))
    (while (and (eq outcome pending) (< count 512)
                (< (- (float-time) start) 0.002))
      (setq outcome (funcall function value))
      (cl-incf count))
    outcome))

(defun che-session-publication-seal--pair-step (pair)
  "Compare private PAIR ranges under the owned shared slice budget."
  (che-session-publication-seal--advance #'che-session-publication-json-pair-step pair 'pending))

(defun che-session-publication-seal-close (operation)
  "Close OPERATION's asynchronous resources and captured data once.
Verified private publication data survives cleanup until its single synchronous
take; it owns no timer or cursor. Cancellation never produces that handoff."
  (unless (che-session-publication-seal-closed operation)
    (setf (che-session-publication-seal-closed operation) t)
    (cl-incf (che-session-publication-seal-generation operation))
    (when (timerp (che-session-publication-seal-timer operation))
      (cancel-timer (che-session-publication-seal-timer operation))))
  (when (che-session-publication-seal-comparison operation)
    (che-session-publication-json-close (che-session-publication-seal-comparison operation)))
  (when (che-session-publication-seal-pair operation)
    (che-session-publication-json-pair-close (che-session-publication-seal-pair operation)))
  (dolist (capture (list (che-session-publication-seal-capture operation)
                        (che-session-publication-seal-predecessor-capture operation)))
    (when capture (che-session-publication-capture-close capture)))
  (setf (che-session-publication-seal-timer operation) nil
        (che-session-publication-seal-capture operation) nil
        (che-session-publication-seal-predecessor-capture operation) nil
        (che-session-publication-seal-comparison operation) nil
        (che-session-publication-seal-pair operation) nil
        (che-session-publication-seal-expected operation) nil
        (che-session-publication-seal-digest operation) nil)
  (if (che-session-publication-seal-verified operation)
      (unless (che-session-publication-seal-handoff-timer operation)
        ;; Publication must consume this before yielding; otherwise it expires.
        (condition-case nil
            (setf (che-session-publication-seal-handoff-timer operation)
                  (run-at-time 0 nil #'che-session-publication-seal--drop-handoff operation))
          (error (che-session-publication-seal--drop-handoff operation))))
    (che-session-publication-seal--drop-handoff operation)))

(defun che-session-publication-seal--drop-handoff (operation)
  "Drop OPERATION's private final-check handoff, including source references."
  (when (timerp (che-session-publication-seal-handoff-timer operation))
    (cancel-timer (che-session-publication-seal-handoff-timer operation)))
  (dolist (guard (list (che-session-publication-seal-guard operation)
                      (che-session-publication-seal-predecessor-guard operation)))
    (when guard (che-session-publication-capture-close guard)))
  ;; The admitted history witness is needed through the final guard, but must
  ;; not survive in the verifier's source or returned publication snapshot.
  (when (che-session-publication-seal-source operation)
    (setf (plist-get (che-session-publication-seal-source operation) :predecessor-view) nil))
  (when (che-session-publication-seal-snapshot operation)
    (setf (plist-get (che-session-publication-seal-snapshot operation) :predecessor-view) nil))
  (setf (che-session-publication-seal-handoff-timer operation) nil
        (che-session-publication-seal-guard operation) nil
        (che-session-publication-seal-predecessor-guard operation) nil
        (che-session-publication-seal-snapshot operation) nil
        (che-session-publication-seal-source operation) nil
        (che-session-publication-seal-predecessor operation) nil
        (che-session-publication-seal-verified operation) nil))

(defun che-session-publication-seal-take (operation)
  "Take OPERATION's verified snapshot once after the owner's cleanup.
Recheck the current sealed source and authoritative predecessor synchronously;
no serialized bytes are regenerated here. A changed root or leaf refuses."
  (unwind-protect
      (let* ((source (che-session-publication-seal-source operation))
             (key (plist-get source :store-key))
             (predecessor (gethash key che-session--committed-views)))
        (unless (and (che-session-publication-seal-closed operation)
                     (che-session-publication-seal-verified operation)
                     (che-session-publication-capture-matches-value-p
                      (che-session-publication-seal-guard operation) source)
                     (if (che-session-publication-seal-predecessor-guard operation)
                         (che-session-publication-capture-matches-value-p
                          (che-session-publication-seal-predecessor-guard operation) predecessor)
                       (eq predecessor (che-session-publication-seal-predecessor operation))))
          (error "Session sealed publication source changed"))
        (che-session-publication-seal-snapshot operation))
    (che-session-publication-seal--drop-handoff operation)))

(defun che-session-publication-seal--compare-composition (operation)
  "Compare OPERATION's candidate with its captured current predecessor plus delta."
  (let* ((snapshot (che-session-publication-seal-snapshot operation))
         (previous (che-session-publication-seal-predecessor-capture operation))
         (composed (che-session--view-compose
                    (che-session-publication-capture-snapshot previous)
                    (plist-get snapshot :entries))))
    (setf (che-session-publication-seal-pair-purpose operation) 'composition
          (che-session-publication-seal-pair operation)
          (che-session-publication-json-pair-create
           (che-session-publication-seal--records (plist-get snapshot :view))
           (che-session-publication-seal--records composed)))))

(defun che-session-publication-seal-check (operation)
  "Return OPERATION's one-use store checker with owned sliced verification."
  (lambda (_value _handle done)
    (when (che-session-publication-seal-used operation) (error "Sealed verifier already used"))
    (setf (che-session-publication-seal-used operation) t)
    (let* ((source (che-session-publication-seal-source operation))
           (predecessor (gethash (plist-get source :store-key) che-session--committed-views)))
      (setf (che-session-publication-seal-predecessor operation) predecessor
            (che-session-publication-seal-capture operation)
            (che-session-publication-capture-create-value source))
      (when (and predecessor (plist-get source :entries))
        (setf (che-session-publication-seal-predecessor-capture operation)
              (che-session-publication-capture-create-value predecessor))))
    (cl-labels
        ((finish (verdict)
           (when (eq verdict 'verified)
             (setf (che-session-publication-seal-verified operation) t
                   (che-session-publication-seal-guard operation)
                   (copy-che-session-publication-capture (che-session-publication-seal-capture operation))
                   (che-session-publication-seal-predecessor-guard operation)
                   (and (che-session-publication-seal-predecessor-capture operation)
                        (copy-che-session-publication-capture
                         (che-session-publication-seal-predecessor-capture operation)))))
           (funcall done verdict))
         (schedule ()
           (let ((token (cl-incf (che-session-publication-seal-generation operation))))
             (condition-case nil
                 (setf (che-session-publication-seal-timer operation)
                       (run-at-time 0.001 nil #'tick token))
               (error (finish 'refused)))))
         (tick (token)
           (when (and (not (che-session-publication-seal-closed operation))
                      (= token (che-session-publication-seal-generation operation)))
             (setf (che-session-publication-seal-timer operation) nil)
             (condition-case nil
                 (let ((capture (che-session-publication-seal-capture operation))
                       (previous (che-session-publication-seal-predecessor-capture operation))
                       (comparison (che-session-publication-seal-comparison operation))
                       (pair (che-session-publication-seal-pair operation)))
                   (cond
                    (pair
                     (pcase (che-session-publication-seal--pair-step pair)
                       ('pending (schedule))
                       ('equal
                        (if (eq (che-session-publication-seal-pair-purpose operation) 'predecessor)
                            (progn
                              (che-session-publication-json-pair-close pair)
                              (che-session-publication-seal--compare-composition operation)
                              (schedule))
                          (finish 'verified)))
                       (_ (finish 'refused))))
                    (comparison
                     (pcase (che-session-publication-seal--advance
                             #'che-session-publication-json-step comparison 'pending)
                       ('pending (schedule))
                       ('equal
                        (let* ((snapshot (che-session-publication-seal-snapshot operation))
                               (admitted (plist-get snapshot :predecessor-view)))
                          (cond
                           ((and admitted (not previous)) (finish 'refused))
                           (previous
                            (if admitted
                                (setf (che-session-publication-seal-pair-purpose operation) 'predecessor
                                      (che-session-publication-seal-pair operation)
                                      (che-session-publication-json-pair-create
                                       (che-session-publication-seal--records
                                        (che-session-publication-capture-snapshot previous))
                                       (che-session-publication-seal--records admitted)))
                              (che-session-publication-seal--compare-composition operation))
                            (schedule))
                           (t (finish 'verified)))))
                       (_ (finish 'refused))))
                    ((not (che-session-publication-capture-ready capture))
                     (che-session-publication-seal--advance
                      #'che-session-publication-capture-step capture nil) (schedule))
                    ((and previous (not (che-session-publication-capture-ready previous)))
                     (che-session-publication-seal--advance
                      #'che-session-publication-capture-step previous nil) (schedule))
                    (t
                     (let* ((snapshot (che-session-publication-capture-snapshot capture))
                            (records (if (eq (plist-get snapshot :kind) 'replace-jsonl)
                                         (che-session-publication-seal--records (plist-get snapshot :view))
                                       (plist-get snapshot :entries))))
                       (unless (equal (plist-get snapshot :digest)
                                      (che-session-publication-seal-digest operation))
                         (error "Session seal digest changed after submission"))
                       (setf (che-session-publication-seal-snapshot operation) snapshot
                             (che-session-publication-seal-comparison operation)
                             (che-session-publication-json-create-records
                              records (che-session-publication-seal-expected operation)))
                       (schedule)))))
               (error (finish 'refused))))))
      (schedule)
      (lambda () (che-session-publication-seal-close operation)))))

(defun che-session-publication-seal-compose (first second)
  "Sequence two owned checkers without changing the store's verdict protocol.
Register both cleanups before inline completion can reach the store."
  (cond ((null first) second)
        ((null second) first)
        (t
    (lambda (value handle done)
      (let (cleanups closed)
        (cl-labels
            ((close ()
               (unless closed
                 (setq closed t)
                 (let (failed)
                   (dolist (cleanup cleanups)
                     (when cleanup
                       (condition-case nil (funcall cleanup) (error (setq failed t)))))
                   (setq cleanups nil)
                   (when failed (error "Publication checker cleanup failed")))))
             (start (checker next)
               (let ((inside t) resolved verdict)
                 (let ((cleanup
                        (funcall checker value handle
                                 (lambda (outcome)
                                   (unless (or closed resolved)
                                     (setq resolved t verdict outcome)
                                     (unless inside (funcall next verdict)))))))
                   (unless (or (null cleanup) (functionp cleanup))
                     (error "Invalid publication checker cleanup"))
                   (push cleanup cleanups))
                 (setq inside nil)
                 (when resolved (funcall next verdict)))))
          (condition-case error-data
              (start first (lambda (verdict)
                             (if (eq verdict 'verified)
                                 (condition-case nil (start second done)
                                   (error (funcall done 'refused)))
                               (funcall done 'refused))))
            (error (close) (signal (car error-data) (cdr error-data))))
          #'close))))))

(provide 'che-session-publication-seal)
;;; che-session-publication-seal.el ends here
