;;; che-session-publication-check.el --- Owned live JSONL verification -*- lexical-binding: t -*-
;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/
(require 'che-session-publication-view)
(require 'che-session-publication-json)

(defun che-session-publication-check--step-batch (function cursor pending)
  "Advance CURSOR at most4096 nodes under one shared soft2ms slice.
FUNCTION advances at most64 nodes per call and receives remaining time.
Return its final outcome; never start another call after a slow advance."
  (let ((start (float-time)) (count 0) (outcome pending) remaining)
    (while (and (eq outcome pending) (< count 64)
                (> (setq remaining (- 0.002 (- (float-time) start))) 0))
      (setq outcome (funcall function cursor 64 remaining))
      (cl-incf count))
    outcome))

(defun che-session-publication-check-create (session expected)
  "Return one store publication checker for SESSION against private EXPECTED.
EXPECTED is exact immutable UTF8 JSONL bytes, not a revision or object identity.
The store owns deadline and adoption. The final live capture recheck remains
synchronous; this operation does not establish end-to-end latency acceptance."
  (unless (and (che-session-p session) (stringp expected)
               (not (multibyte-string-p expected))
               (<= (length expected) (* 64 1024 1024)))
    (error "Invalid live publication comparison"))
  (let ((authority (che-session--authority-key session)) used)
    (lambda (_value handle done)
      (when used (error "Publication checker already used"))
      (setq used t)
      (let ((capture (che-session-publication-capture-create session))
            view comparison environment timer closed (generation 0))
        (cl-labels
            ((close ()
               (unless closed
                 (setq closed t generation (1+ generation))
                 (when (timerp timer) (cancel-timer timer))
                 (setq timer nil)
                 (when comparison (che-session-publication-json-close comparison))
                 (when view (che-session-publication-view-close view))
                 (che-session-publication-capture-close capture)
                 (setq session nil expected nil comparison nil environment nil
                       view nil capture nil)))
             (finish (verdict &optional reason)
               (unless closed
                 (when (and reason (che-session-store-handle-p handle))
                   (setf (che-session-store-handle-reason handle) reason))
                 ;; DONE synchronously returns to the owning store. Its cleanup
                 ;; closes this operation before adoption in the same callback.
                 (funcall done verdict)))
             (schedule ()
               (setq generation (1+ generation))
               (condition-case nil
                   (setq timer (run-at-time 0.001 nil #'tick generation))
                 (error (finish 'refused "live checker schedule failed"))))
             (tick (token)
               (when (and (not closed) (= token generation))
                 (setq timer nil)
                 (condition-case nil
                     (cond
                      (comparison
                       (pcase (che-session-publication-check--step-batch
                                #'che-session-publication-json-step comparison 'pending)
                         ('pending (schedule))
                         ('equal
                          (cond
                           ((not (equal authority (che-session--authority-key session)))
                            (finish 'refused "live checker authority changed"))
                           ((not (equal environment (che-session-publication-view--environment)))
                            (finish 'refused "live checker timestamp environment changed"))
                           ((not (che-session-publication-capture-matches-p capture session))
                            (finish 'refused "live checker captured source changed"))
                           (t (finish 'verified))))
                         (_ (finish 'refused
                                    (format "live checker JSON mismatch at byte %d"
                                            (che-session-publication-json-offset comparison))))))
                      (view
                       (if (che-session-publication-check--step-batch
                            #'che-session-publication-view-step view nil)
                           (let ((records (che-session-publication-view-take view)))
                             (setq comparison
                                   (che-session-publication-json-create-records
                                    (cons (plist-get records :header)
                                          (cons (plist-get records :state)
                                                (plist-get records :messages)))
                                    expected))
                             (schedule))
                         (schedule)))
                      (t
                       (when (che-session-publication-check--step-batch
                              #'che-session-publication-capture-step capture nil)
                         (setq view (che-session-publication-view-create capture)
                               environment (che-session-publication-view-environment view)))
                       (schedule)))
                   (error (finish 'refused
                                  (cond (comparison "live checker comparison failed")
                                        (view "live checker view failed")
                                        (t "live checker capture failed"))))))))
          (schedule)
          #'close)))))

(provide 'che-session-publication-check)
;;; che-session-publication-check.el ends here
