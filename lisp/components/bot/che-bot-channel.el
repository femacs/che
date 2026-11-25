;;; che-bot-channel.el --- Pluggable channel Port & local/HTTP reference adapter -*- lexical-binding: t; -*-

;;; Commentary:
;; Defines the pluggable `channel' adapter contract with per-group isolated
;; sessions, outbound delivery queue, and disconnect/reconnect recovery with
;; zero dropped messages.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-config)
(require 'che-session)

(cl-defstruct (che-bot-channel-adapter (:constructor che-bot-channel-adapter-create))
  name
  (connected-p t)
  (sessions (make-hash-table :test 'equal))  ; group-id -> che-session
  (outbox nil)
  (delivered nil)
  (send-fn nil)
  (on-message nil))

(defun che-bot-channel-make-local (&optional opts)
  "Construct an isolated in-process/loopback reference channel adapter."
  (let* ((prof (or (plist-get opts :profile) "default"))
         (root (plist-get opts :root))
         (cwd (or (plist-get opts :cwd) default-directory))
         (ad nil))
    (setq ad
          (che-bot-channel-adapter-create
           :name (or (plist-get opts :name) "local")
           :connected-p t
           :on-message (plist-get opts :on-message)
           :send-fn (plist-get opts :send-fn)))
    (ignore prof root cwd)
    ad))

(defun che-bot-channel-session-for-group (adapter profile group-id &optional root cwd)
  "Return isolated `che-session' bound to GROUP-ID under PROFILE."
  (or (gethash group-id (che-bot-channel-adapter-sessions adapter))
      (let ((sess (che-session-create
                   :profile profile :root root :cwd (or cwd default-directory)
                   :title (format "group:%s" group-id))))
        (puthash group-id sess (che-bot-channel-adapter-sessions adapter))
        sess)))

(defun che-bot-channel-flush (adapter)
  "Flush queued outbound messages when ADAPTER is connected."
  (when (che-bot-channel-adapter-connected-p adapter)
    (let ((pending (nreverse (che-bot-channel-adapter-outbox adapter))))
      (setf (che-bot-channel-adapter-outbox adapter) nil)
      (dolist (msg pending)
        (when-let* ((fn (che-bot-channel-adapter-send-fn adapter)))
          (funcall fn msg))
        (push msg (che-bot-channel-adapter-delivered adapter))))
    t))

(defun che-bot-channel-send (adapter group-id text &optional meta)
  "Queue and deliver outbound message TEXT to GROUP-ID across ADAPTER."
  (let ((msg `((id . ,(che-host-uuid "cmsg"))
               (group_id . ,group-id)
               (text . ,text)
               (meta . ,(or meta (che-host-empty-object)))
               (ts . ,(che-host-iso8601)))))
    (push msg (che-bot-channel-adapter-outbox adapter))
    (che-bot-channel-flush adapter)
    msg))

(defun che-bot-channel-disconnect (adapter)
  "Simulate transport disconnect on ADAPTER (buffers outbound messages safely)."
  (setf (che-bot-channel-adapter-connected-p adapter) nil))

(defun che-bot-channel-reconnect (adapter)
  "Reconnect ADAPTER and flush buffered messages without loss."
  (setf (che-bot-channel-adapter-connected-p adapter) t)
  (che-bot-channel-flush adapter))

(defun che-bot-channel-receive (adapter profile group-id text &optional root cwd)
  "Receive inbound message TEXT for GROUP-ID, isolated per group session."
  (let ((sess (che-bot-channel-session-for-group adapter profile group-id root cwd)))
    (che-session-append sess 'user `((text . ,text) (group_id . ,group-id)))
    (when-let* ((fn (che-bot-channel-adapter-on-message adapter)))
      (funcall fn sess text group-id))
    sess))

(provide 'che-bot-channel)
;;; che-bot-channel.el ends here
