;;; che-mailbox.el --- Persistent cross-session/ACP mailbox & wake routing -*- lexical-binding: t; -*-

;;; Commentary:
;; Append-only `mailbox.jsonl' message bus addressing `local://<session-id>'
;; and `acp://<agent>' targets with `steer', `queue', and `wake' delivery modes.
;; Supports restart recovery without losing undelivered queued messages.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-config)
(require 'che-kernel)
(require 'che-acp-client)
(require 'che-mailbox-subagent)

(defvar che-mailbox--handlers (make-hash-table :test 'equal)
  "In-memory live target registry mapping address -> handler plist.
Handler keys: :state (`idle'|`running'), :steer fn, :wake fn, :queue fn.")

(defun che-mailbox--path (profile &optional root)
  "Return append-only `mailbox.jsonl' path for PROFILE under ROOT."
  (expand-file-name "mailbox.jsonl"
                    (che-config-profile-dir profile root)))

(defun che-mailbox-register-target (address handler-plist)
  "Register live target ADDRESS (e.g. `local://s1') with HANDLER-PLIST."
  (puthash address handler-plist che-mailbox--handlers)
  handler-plist)

(defun che-mailbox-unregister-target (address)
  "Remove live target ADDRESS from in-memory router."
  (remhash address che-mailbox--handlers))

(defun che-mailbox-list-undelivered (profile target &optional root)
  "Return pending messages for TARGET from PROFILE `mailbox.jsonl'."
  (let ((file (che-mailbox--path profile root))
        (msgs (make-hash-table :test 'equal))
        (order nil))
    (when (file-regular-p file)
      (dolist (line (split-string (che-host-read-file file) "\n" t))
        (condition-case nil
            (let* ((row (che-host-json-decode line))
                   (op (che-types-alist-get row 'op))
                   (mid (che-types-alist-get row 'id))
                   (to (che-types-alist-get row 'to)))
              (cond
               ((and (string= op "enqueue") (string= to target))
                (unless (gethash mid msgs) (push mid order))
                (puthash mid row msgs))
               ((string= op "ack")
                (remhash mid msgs))))
          (error nil))))
    (let ((out nil))
      (dolist (mid (nreverse order))
        (when-let* ((m (gethash mid msgs)))
          (push m out)))
      (nreverse out))))

(defun che-mailbox-ack (profile message-id &optional root)
  "Persist delivery acknowledgement for MESSAGE-ID in PROFILE mailbox."
  (che-host-append-line
   (che-mailbox--path profile root)
   (che-host-json-encode `((op . "ack") (id . ,message-id) (ts . ,(che-host-iso8601)))))
  t)

(defun che-mailbox-send (spec &optional acp-conn)
  "Send message described by SPEC plist across `local://' or `acp://' routes.
SPEC keys: :profile :root :from :to :mode (`steer'|`queue'|`wake') :text.
Returns plist (:id ID :delivered BOOL :mode MODE)."
  (let* ((profile (or (plist-get spec :profile) "default"))
         (root (plist-get spec :root))
         (from (or (plist-get spec :from) "local://system"))
         (to (or (plist-get spec :to) ""))
         (mode (or (plist-get spec :mode) 'queue))
         (text (or (plist-get spec :text) ""))
         (mid (che-host-uuid "msg"))
         (row `((op . "enqueue")
                (id . ,mid)
                (ts . ,(che-host-iso8601))
                (from . ,from)
                (to . ,to)
                (mode . ,(if (symbolp mode) (symbol-name mode) mode))
                (text . ,text))))
    (che-host-append-line (che-mailbox--path profile root) (che-host-json-encode row))
    (let ((handler (gethash to che-mailbox--handlers))
          (delivered nil))
      (cond
       ((and (string-prefix-p "acp://" to) acp-conn)
        (che-acp-client-prompt acp-conn (substring to 6) text #'ignore)
        (che-mailbox-ack profile mid root)
        (setq delivered t))
       (handler
        (let ((st (if (functionp (plist-get handler :state))
                      (funcall (plist-get handler :state))
                    (plist-get handler :state))))
          (cond
           ((and (eq st 'running) (memq mode '(steer queue))
                 (functionp (plist-get handler :steer)))
            (funcall (plist-get handler :steer) text)
            (che-mailbox-ack profile mid root)
            (setq delivered t))
           ((and (eq st 'idle) (eq mode 'wake)
                 (functionp (plist-get handler :wake)))
            (che-mailbox-ack profile mid root)
            (funcall (plist-get handler :wake) text row)
            (setq delivered t))
           ((functionp (plist-get handler :queue))
            (funcall (plist-get handler :queue) row)
            (setq delivered nil))))))
      (list :id mid :delivered delivered :mode mode :to to))))

(defun che-mailbox-register (ctx)
  "Register cross-agent mailbox service on kernel context CTX."
  (che-kernel-register
   ctx
   (list :name 'mailbox
         :purpose "Deliver session messages and coordinate child runs."
         :provides '(mailbox)
         :requires '(config)
         :activate
         (lambda (_fiber)
           (list
            (cons 'mailbox
                  (lambda (op &rest args)
                    (pcase op
                      ('send (apply #'che-mailbox-send args))
                      ('ack (apply #'che-mailbox-ack args))
                      ('pending (apply #'che-mailbox-list-undelivered args))
                      ('register-target (apply #'che-mailbox-register-target args))
                      ('spawn-subagent (apply #'che-subagent-spawn ctx args))
                      (_ (error "Unknown mailbox op: %S" op))))))))))

(defun che-mailbox-spawn-subagent (ctx opts done-fn)
  "Spawn a bounded fresh or prefix-fork subagent via CTX kernel loop."
  (che-subagent-spawn ctx opts done-fn))

(provide 'che-mailbox)
;;; che-mailbox.el ends here
