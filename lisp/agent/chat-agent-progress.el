;;; chat-agent-progress.el --- Detect and recover stalled Agent work -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; A model may keep issuing valid tool calls while making no task progress.
;; This module tracks that condition without knowing providers, models, tools,
;; or programming languages.  The loop supplies semantic action classes and
;; receives a request-only recovery reminder or an explicit stop reason.

;;; Code:

(require 'cl-lib)
(require 'seq)

(defconst chat-agent-progress-warning-threshold 6
  "Equivalent inspection calls before the Agent receives a reminder.")

(defconst chat-agent-progress-stop-threshold 12
  "Equivalent inspection calls before the Agent stops as stagnant.")

(cl-defstruct (chat-agent-progress-state
               (:constructor chat-agent-progress-state-create))
  last-inspection-key
  (same-inspection-count 0)
  (warning-count 0)
  reminder
  stop-reason)

(defun chat-agent-progress-state-to-alist (state)
  "Return a JSON-safe durable projection of progress STATE."
  `((lastInspectionKey .
                       ,(chat-agent-progress-state-last-inspection-key state))
    (sameInspectionCount .
                         ,(chat-agent-progress-state-same-inspection-count
                           state))
    (warningCount . ,(chat-agent-progress-state-warning-count state))
    (reminder . ,(chat-agent-progress-state-reminder state))
    (stopReason . ,(chat-agent-progress-state-stop-reason state))))

(defun chat-agent-progress-state-from-alist (data)
  "Rebuild and validate an Agent progress state from durable DATA."
  (let* ((get (lambda (key) (or (cdr (assq key data))
                                (cdr (assoc (symbol-name key) data)))))
         (counts (mapcar (lambda (key) (funcall get key))
                         '(sameInspectionCount warningCount))))
    (unless (and (listp data)
                 (seq-every-p (lambda (value)
                                (and (integerp value) (>= value 0)))
                              counts)
                 (seq-every-p
                  (lambda (value) (or (null value) (stringp value)))
                  (list (funcall get 'lastInspectionKey)
                        (funcall get 'reminder)
                        (funcall get 'stopReason))))
      (error "Invalid durable Agent progress state"))
    (chat-agent-progress-state-create
     :last-inspection-key (funcall get 'lastInspectionKey)
     :same-inspection-count (nth 0 counts)
     :warning-count (nth 1 counts)
     :reminder (funcall get 'reminder)
     :stop-reason (funcall get 'stopReason))))

(defun chat-agent-progress--reset (state)
  "Reset transient no-progress facts on STATE."
  (setf (chat-agent-progress-state-last-inspection-key state) nil
        (chat-agent-progress-state-same-inspection-count state) 0
        (chat-agent-progress-state-warning-count state) 0
        (chat-agent-progress-state-reminder state) nil
        (chat-agent-progress-state-stop-reason state) nil)
  state)

(defun chat-agent-progress--warning (state reason)
  "Record a request-only recovery warning on STATE for REASON."
  (setf (chat-agent-progress-state-warning-count state)
        (1+ (chat-agent-progress-state-warning-count state))
        (chat-agent-progress-state-reminder state)
        (format
         (concat
          "[agent progress recovery required]\n"
          "The run is stalled: %s.\n"
          "Do not repeat another inspection merely to revisit evidence already read. "
          "Use the current evidence to perform one precise corrective action, choose "
          "a different inspection target, mutation or verification tool, or report "
          "a concrete blocker.")
         reason))
  (list :event 'stagnation-detected
        :inspection-count
        (chat-agent-progress-state-same-inspection-count state)
        :repeat-count
        (chat-agent-progress-state-same-inspection-count state)
        :warning-count
        (chat-agent-progress-state-warning-count state)))

(defun chat-agent-progress-observe (state kind &optional key)
  "Record one semantic action KIND on STATE and return an event plist.

KIND is `error', `inspection', `progress', or `neutral'.  KEY identifies an
inspection target without retaining tool arguments or output.  `progress'
means a successful task mutation or verification, not bookkeeping such as
creating a plan.  The return value is nil or describes a detected/recovered
stagnation event."
  (if (chat-agent-progress-state-stop-reason state)
      nil
    (pcase kind
    ('error nil)
    ('progress
     (let ((recovered (chat-agent-progress-state-reminder state)))
       (chat-agent-progress--reset state)
       (and recovered (list :event 'stagnation-recovered))))
    ('neutral nil)
    ('inspection
     (if (equal key (chat-agent-progress-state-last-inspection-key state))
         (setf (chat-agent-progress-state-same-inspection-count state)
               (1+ (chat-agent-progress-state-same-inspection-count state)))
       (setf (chat-agent-progress-state-last-inspection-key state) key
             (chat-agent-progress-state-same-inspection-count state) 1))
     (cond
      ((>= (chat-agent-progress-state-same-inspection-count state)
           chat-agent-progress-stop-threshold)
       (setf (chat-agent-progress-state-stop-reason state)
             (format
              (concat "Agent repeated the same inspection target %d times "
                      "without changing strategy")
              (chat-agent-progress-state-same-inspection-count state)))
       (list :event 'stagnation-stopped
             :inspection-count
             (chat-agent-progress-state-same-inspection-count state)))
      ((and (null (chat-agent-progress-state-reminder state))
            (>= (chat-agent-progress-state-same-inspection-count state)
                chat-agent-progress-warning-threshold))
       (chat-agent-progress--warning
        state
        (format "the same inspection target was queried %d times"
                (chat-agent-progress-state-same-inspection-count state))))
      (t nil)))
      (_ (error "Unknown Agent progress action: %S" kind)))))

(provide 'chat-agent-progress)
;;; chat-agent-progress.el ends here
