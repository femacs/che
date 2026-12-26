;;; che-spill.el --- Large tool output spilling and 60/40 truncation -*- lexical-binding: t; -*-

;;; Commentary:
;; When tool output exceeds `che-spill-threshold-chars' (default 16384),
;; persists the full output under <session-dir>/spills/<call-id>.log and
;; returns a bounded summary preserving the first 60% and last 40%.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)

(defconst che-spill-threshold-chars 16384
  "Maximum character count returned inline before spilling to disk.")

(defun che-spill--safe-id (call-id)
  "Sanitize CALL-ID into a safe filename component."
  (let ((raw (if (and (stringp call-id) (not (string-empty-p call-id)))
                 call-id
               (che-host-uuid "call"))))
    (replace-regexp-in-string "[^A-Za-z0-9._-]" "_" raw)))

(defun che-spill-format-summary (text threshold path total-chars)
  "Build a 60% head / 40% tail summary of TEXT fitting around THRESHOLD.
PATH is the full spill file path; TOTAL-CHARS is the original char length."
  (let* ((head-budget (max 128 (/ (* threshold 55) 100)))
         (tail-budget (max 128 (/ (* threshold 35) 100)))
         (head (substring text 0 (min head-budget total-chars)))
         (tail-start (max (length head) (- total-chars tail-budget)))
         (tail (substring text tail-start total-chars))
         (omitted (max 0 (- tail-start (length head)))))
    (format "%s\n\n... [output truncated: omitted %d of %d chars; full log saved at %s] ...\n\n%s"
            head omitted total-chars path tail)))

(defun che-spill-process (text session-dir call-id &optional threshold)
  "Spill TEXT if longer than THRESHOLD (default `che-spill-threshold-chars').
Writes `<session-dir>/spills/<call-id>.log` when SESSION-DIR is non-nil.
Returns plist `(:spilled BOOL :path PATH-OR-NIL :total-chars N :text STRING)'."
  (let* ((str (if (stringp text) text (format "%s" (or text ""))))
         (limit (or threshold che-spill-threshold-chars))
         (len (length str)))
    (if (<= len limit)
        (list :spilled nil :path nil :total-chars len :text str)
      (let* ((safe-id (che-spill--safe-id call-id))
             (spill-dir (when (and (stringp session-dir)
                                   (not (string-empty-p session-dir)))
                          (expand-file-name "spills" session-dir)))
             (spill-path (if spill-dir
                             (expand-file-name (format "%s.log" safe-id) spill-dir)
                           (format "<memory>/spills/%s.log" safe-id))))
        (when spill-dir
          (che-host-write-file spill-path str))
        (list :spilled t
              :path (if spill-dir spill-path nil)
              :total-chars len
              :text (che-spill-format-summary str limit spill-path len))))))

(defun che-spill-read-range (path &optional offset limit)
  "Read substring from spilled file PATH starting at OFFSET up to LIMIT chars."
  (let* ((content (che-host-read-file path))
         (len (length content))
         (start (max 0 (min len (or offset 0))))
         (end (min len (+ start (or limit 8192)))))
    (substring content start end)))

(defun che-spill-register (ctx)
  "Register the spill manager component on kernel context CTX."
  (che-kernel-register
   ctx
   (list :name 'spill
         :purpose "Store oversized results outside model context."
         :provides '(spill)
         :requires '()
         :activate
         (lambda (_fiber)
           (list
            (cons 'spill
                  (lambda (op &rest args)
                    (pcase op
                      ('process (apply #'che-spill-process args))
                      ('read-range (apply #'che-spill-read-range args))
                      ('threshold che-spill-threshold-chars)
                      (_ (error "Unknown spill op: %S" op))))))))))

(provide 'che-spill)
;;; che-spill.el ends here
