;;; che-session-model-preparation.el --- Owned model byte preparation -*- lexical-binding: t -*-
;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/
(require 'che-session)
(require 'che-session-publication-json)

(defun che-session-model-preparation-run (seal baseline callback)
  "Prepare owned SEAL and frozen BASELINE under the store's deadline.
CALLBACK receives the completed private seal, exact payload and baseline bytes,
or three nil values on refusal. Return the owned cleanup. No I/O or effects."
  (let ((phase 'compare) pair encoder chunks baseline-bytes timer closed
        (generation 0) finished)
    (cl-labels
        ((records (view)
           (cons (plist-get view :header)
                 (cons (plist-get view :state) (plist-get view :messages))))
         (close ()
           (unless closed
             (setq closed t generation (1+ generation))
             (when (timerp timer) (cancel-timer timer))
             (when pair (che-session-publication-json-pair-close pair))
             (when encoder (che-session-publication-json-close encoder))
             (setq seal nil baseline nil baseline-bytes nil chunks nil
                   timer nil pair nil encoder nil callback nil)))
         (finish (ready payload)
           (unless (or closed finished)
             (setq finished t)
             (if ready
                 (progn
                   (setf (plist-get seal :digest) (secure-hash 'sha256 payload))
                   (funcall callback seal payload baseline-bytes))
               (funcall callback nil nil nil))))
         (schedule ()
           (unless (or closed finished)
             (setq generation (1+ generation))
             (condition-case nil
                 (setq timer (run-at-time 0.001 nil #'tick generation))
               (error (finish nil nil)))))
         (encode-step ()
           (let ((outcome (che-session-publication-json-step encoder)))
             (when-let* ((chunk (che-session-publication-json-take-chunk encoder)))
               (push chunk chunks))
             outcome))
         (advance (function)
           (let ((start (float-time)) (count 0) (outcome 'pending))
             (while (and (eq outcome 'pending) (< count 256)
                         (< (- (float-time) start) 0.002))
               (setq outcome (funcall function)) (cl-incf count))
             outcome))
         (tick (token)
           (when (and (not closed) (not finished) (= token generation))
             (setq timer nil)
             (condition-case nil
                 (pcase phase
                   ('compare
                    (if (null pair)
                        (setq phase 'baseline)
                      (pcase (advance (lambda () (che-session-publication-json-pair-step pair)))
                        ('equal
                         ;; Keep the admitted predecessor until publication:
                         ;; a later state entry may hide an intervening edit.
                         (setq pair nil phase 'baseline))
                        ('pending nil) (_ (finish nil nil))))
                    (unless closed (schedule)))
                   ((or 'baseline 'payload)
                    (unless encoder
                      (setq chunks nil
                            encoder (che-session-publication-json-create-records-encoder
                                     (if (eq phase 'baseline) (records baseline)
                                       (if (eq (plist-get seal :kind) 'replace-jsonl)
                                           (records (plist-get seal :view))
                                         (plist-get seal :entries))))))
                    (pcase (advance #'encode-step)
                      ('pending (schedule))
                      ('encoded
                       (let ((bytes (apply #'concat (nreverse chunks))))
                         (che-session-publication-json-close encoder)
                         (setq encoder nil chunks nil)
                         (if (eq phase 'baseline)
                             (progn (setq baseline-bytes bytes baseline nil phase 'payload)
                                    (schedule))
                           (finish t bytes))))
                      (_ (finish nil nil)))))
               (error (finish nil nil))))))
      (condition-case nil
          (progn
            (when (plist-get seal :predecessor-view)
              (setq pair (che-session-publication-json-pair-create
                          (records (plist-get seal :view))
                          (records (che-session--view-compose
                                    (plist-get seal :predecessor-view)
                                    (plist-get seal :entries))))))
            (schedule))
        (error (finish nil nil)))
      #'close)))

(provide 'che-session-model-preparation)
;;; che-session-model-preparation.el ends here
