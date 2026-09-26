;;; che-agent-transcript.el --- Persist ordered agent messages -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Helpers for host UIs that persist messages emitted by the agent loop.
;; The loop owns ordering; hosts decide when to render.

;;; Code:

(require 'cl-lib)
(require 'che-session)

(defun che-agent-transcript-persistable-p (message)
  "Return non-nil when MESSAGE should be written to user history."
  (memq (che-message-role message) '(:assistant :tool)))

(defun che-agent-transcript-message-exists-p (session message-id)
  "Return non-nil when SESSION already contains MESSAGE-ID."
  (and message-id
       (cl-find message-id
                (che-session-messages session)
                :key #'che-message-id
                :test #'equal)))

(defun che-agent-transcript-persist-message (session message)
  "Persist MESSAGE to SESSION once, preserving loop order."
  (when (and session
             (che-agent-transcript-persistable-p message)
             (not (che-agent-transcript-message-exists-p
                   session
                   (che-message-id message))))
    (che-session-add-message session message)
    message))

(provide 'che-agent-transcript)
;;; che-agent-transcript.el ends here
