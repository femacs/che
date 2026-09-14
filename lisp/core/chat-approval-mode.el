;;; chat-approval-mode.el --- Canonical approval mode vocabulary -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; One closed vocabulary shared by Session persistence and approval execution.
;; This module is deliberately free of Session and runtime dependencies so both
;; layers can require the same authority without a loading-order fallback.

;;; Code:

(defconst chat-approval-modes '(manual guarded dangerous)
  "The three answers to who decides whether a tool call may run.")

(defconst chat-approval--modes-by-name
  '(("manual" . manual)
    ("guarded" . guarded)
    ("dangerous" . dangerous))
  "Closed mapping from configuration text to approval modes.")

(defun chat-approval-normalize-mode (mode)
  "Return the current name for MODE, or nil when it is not a mode.

Accept a declared symbol or exact string without interning input."
  (cond
   ((and (symbolp mode) (memq mode chat-approval-modes)) mode)
   ((stringp mode) (cdr (assoc mode chat-approval--modes-by-name)))
   (t nil)))

(provide 'chat-approval-mode)
;;; chat-approval-mode.el ends here
