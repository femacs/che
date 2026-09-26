;;; che-input-history.el --- Recall what you typed before -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;;; Commentary:

;; A ring of what the user has sent, walked with `M-p' and `M-n' the way
;; every shell and REPL in Emacs does it.
;;
;; The ring is shared across chat buffers rather than kept per buffer.  A
;; question worth asking again is usually worth asking in a different
;; session, and a per-buffer ring would lose it the moment the buffer is
;; killed.
;;
;; Two details are what separate a usable recall from an annoying one.
;; First, a half-written line is not lost: the first `M-p' stashes it and
;; walking back down past the newest entry restores it.  Second, position
;; in the ring is per buffer, so walking history in one session does not
;; move the cursor of another.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'che-i18n)

(defgroup che-input-history nil
  "Recall of previously sent chat input."
  :group 'chat)

(defcustom che-input-history-max 200
  "How many sent inputs to remember."
  :type 'integer
  :group 'che-input-history)

(defcustom che-input-history-file
  (expand-file-name "input-history.eld" "~/.che/")
  "Where the input history is kept between sessions."
  :type 'file
  :group 'che-input-history)

(defvar che-input-history nil
  "Sent inputs, newest first.")

(defvar che-input-history--loaded nil
  "Whether the on-disk history has been read in this Emacs.")

(defvar-local che-input-history--position nil
  "How far back this buffer has walked, or nil when not walking.")

(defvar-local che-input-history--draft nil
  "Text that was in the input area when this buffer started walking.")

;; ------------------------------------------------------------------
;; The ring
;; ------------------------------------------------------------------

(defun che-input-history-add (text)
  "Remember TEXT as sent input.

Blank input is not history.  Neither is a line identical to the one
before it: holding a command down to repeat it should not push out the
rest of the ring."
  (let ((trimmed (string-trim (or text ""))))
    (unless (string-empty-p trimmed)
      (che-input-history-load)
      (unless (equal trimmed (car che-input-history))
        (push trimmed che-input-history)
        (when (> (length che-input-history) che-input-history-max)
          (setq che-input-history
                (seq-take che-input-history che-input-history-max)))
        (che-input-history-save))
      trimmed)))

(defun che-input-history-entries ()
  "Return remembered inputs, newest first."
  (che-input-history-load)
  che-input-history)

;; ------------------------------------------------------------------
;; Persistence
;; ------------------------------------------------------------------

(defun che-input-history-load ()
  "Read the history from disk once per Emacs session."
  (unless che-input-history--loaded
    (setq che-input-history--loaded t)
    (when (file-readable-p che-input-history-file)
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents che-input-history-file)
            (let ((stored (read (current-buffer))))
              (when (and (listp stored) (cl-every #'stringp stored))
                (setq che-input-history stored))))
        ;; A corrupt history is not worth an error on startup; an empty
        ;; ring costs the user a recall, a signal costs them the session.
        (error nil))))
  che-input-history)

(defun che-input-history-save ()
  "Write the history to disk."
  (condition-case nil
      (let ((dir (file-name-directory che-input-history-file)))
        (unless (file-directory-p dir)
          (make-directory dir t))
        (with-temp-file che-input-history-file
          (let ((print-length nil)
                (print-level nil))
            (prin1 che-input-history (current-buffer))
            (insert "\n"))))
    (error nil)))

;; ------------------------------------------------------------------
;; Walking it
;; ------------------------------------------------------------------

(defun che-input-history-reset-position ()
  "Stop walking, so the next `M-p' starts from the newest entry again."
  (setq che-input-history--position nil)
  (setq che-input-history--draft nil))

(defun che-input-history--replace (getter setter text)
  "Put TEXT in the input area, reading the old value with GETTER via SETTER."
  (ignore getter)
  (funcall setter text))

(defun che-input-history-walk (delta getter setter)
  "Move DELTA steps through history, GETTER and SETTER access the input area.

DELTA of 1 goes further back, -1 comes forward.  GETTER returns the text
currently in the input area; SETTER replaces it.  Returns the new
position, or nil when back at the draft."
  (let* ((entries (che-input-history-entries))
         (count (length entries)))
    (if (zerop count)
        (progn (message "%s" (che-i18n 'input-history-empty
                                        "No input history yet"))
               nil)
      ;; Entering the ring: keep whatever was being typed.
      (unless che-input-history--position
        (setq che-input-history--draft (funcall getter)))
      (let ((next (+ (or che-input-history--position -1) delta)))
        (cond
         ((>= next count)
          (message "%s" (che-i18n 'input-history-oldest
                                   "Beginning of input history"))
          (setq che-input-history--position (1- count))
          (che-input-history--replace getter setter (nth (1- count) entries)))
         ((< next 0)
          ;; Walked back out of the ring: the draft returns.
          (che-input-history--replace
           getter setter (or che-input-history--draft ""))
          (che-input-history-reset-position))
         (t
          (setq che-input-history--position next)
          (che-input-history--replace getter setter (nth next entries))))
        che-input-history--position))))

(provide 'che-input-history)
;;; che-input-history.el ends here
