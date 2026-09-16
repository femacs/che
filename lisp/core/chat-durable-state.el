;;; chat-durable-state.el --- Hygiene for durable state files -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Some durable stores are read while the package is loading: the timer
;; registry and the task registry are both opened before the UI exists.  A file
;; those readers cannot understand must not decide whether the editor has a
;; chat client at all.
;;
;; In a pre-1.0 project a store written by an earlier version is obsolete by
;; definition, and obsolete state is discarded rather than migrated.  What this
;; module adds is that discarding is visible and non-destructive: the file is
;; moved aside, named after the moment it was set aside, and reported.  Nothing
;; here can tell whether the operator wants what is in it, so nothing here
;; destroys it.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'chat-event)
(require 'chat-log)

(defun chat-durable-state-quarantine (file label reason)
  "Move FILE aside as unusable durable state and report REASON.

LABEL names the store in the report.  Returns the quarantine path, or nil when
the file is gone or could not be moved.

Never signals: this runs on the package load path, where an error costs the
whole session its chat client, and the caller is already handling a store it
cannot read."
  (when (and (stringp file) (file-exists-p file))
    (let ((target (format "%s.obsolete-%s" file (format-time-string "%Y%m%d%H%M%S"))))
      (if (condition-case nil (progn (rename-file file target t) t) (error nil))
          (progn
            (chat-log "[STATE] %s set aside as unusable: %s (%s)"
                      label reason target)
            (ignore-errors
              (chat-event-emit
               'durable-state-quarantined
               :source 'durable-state
               :payload (list (cons 'store label)
                              (cons 'reason (format "%s" reason))
                              (cons 'path target))))
            target)
        ;; A file that cannot be moved is still a file we cannot read.  Say so
        ;; and let the caller continue with an empty registry.
        (chat-log "[STATE] %s could not be set aside: %s" label reason)
        nil))))

(provide 'chat-durable-state)
;;; chat-durable-state.el ends here
