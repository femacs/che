;;; -*- lexical-binding: t; -*-
;;; che-bot-channel.el --- Isolated group sessions and durable local delivery

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-config)
(require 'che-session)

(cl-defstruct (che-bot-channel-adapter (:constructor che-bot-channel-adapter-create))
  name profile root cwd state-file
  (connected-p t) flushing
  (sessions (make-hash-table :test 'equal)) recent
  (session-limit 32) (queue-limit 256)
  outbox delivered cooldowns send-fn on-message)

(defconst che-bot-channel-state-limit (* 4 1024 1024)
  "Maximum UTF-8 bytes in the pending delivery checkpoint.")

(defun che-bot-channel-make-local (&optional opts)
  "Create a local adapter.  ROOT or :durable enables single-writer persistence.
Restoring a queue never sends it.  Explicitly reconnect to resume delivery."
  (let* ((profile (or (plist-get opts :profile) "default"))
         (root (plist-get opts :root))
         (name (or (plist-get opts :name) "local"))
         (file (when (or root (plist-get opts :durable))
                 (expand-file-name (concat "channel-" (che-host-sha256 name) ".json")
                                   (che-config-profile-subdir profile "bot" root))))
         (saved (when (and file (file-regular-p file))
                  (che-host-json-decode (che-host-read-file file che-bot-channel-state-limit))))
         (pending (che-types-alist-get saved 'pending)))
    (che-bot-channel-adapter-create
     :name name :state-file file :profile profile :root root
     :cwd (or (plist-get opts :cwd) default-directory)
     :queue-limit (max 1 (or (plist-get opts :queue-limit) 256))
     :session-limit (max 1 (or (plist-get opts :session-limit) 32))
     :outbox pending :connected-p (null pending)
     :cooldowns (che-types-alist-get saved 'cooldowns)
     :on-message (plist-get opts :on-message) :send-fn (plist-get opts :send-fn))))

(defun che-bot-channel--commit (adapter pending cooldowns)
  "Commit PENDING and COOLDOWNS before advancing ADAPTER in memory."
  (when-let* ((file (che-bot-channel-adapter-state-file adapter)))
    (let ((text (che-host-json-encode
                 `((pending . ,(vconcat pending)) (cooldowns . ,(vconcat cooldowns))))))
      (when (> (string-bytes text) che-bot-channel-state-limit)
        (error "Channel checkpoint full"))
      (che-host-write-file file text #o600)))
  (setf (che-bot-channel-adapter-outbox adapter) pending
        (che-bot-channel-adapter-cooldowns adapter) cooldowns))

(defun che-bot-channel-session-for-group (adapter profile group-id &optional root cwd)
  "Reopen a stable group session and retain only recently used sessions."
  (let* ((base (or root (che-bot-channel-adapter-root adapter)))
         (dir (che-config-profile-subdir profile "sessions" base))
         (id (concat "group-" (che-host-sha256
                               (che-host-json-encode
                                (vector (che-bot-channel-adapter-name adapter) group-id)))))
         (path (expand-file-name id dir))
         (sessions (che-bot-channel-adapter-sessions adapter))
         (session (or (gethash path sessions)
                      (if (file-regular-p (expand-file-name "events.jsonl" path))
                          (che-session-open path base)
                        (che-session-create
                         :id id :profile profile :root base
                         :cwd (or cwd (che-bot-channel-adapter-cwd adapter))
                         :title (format "group:%s" group-id)))))
         (recent (cons path (delete path (che-bot-channel-adapter-recent adapter))))
         (limit (che-bot-channel-adapter-session-limit adapter)))
    (puthash path session sessions)
    (dolist (old (nthcdr limit recent)) (remhash old sessions))
    (setf (che-bot-channel-adapter-recent adapter) (seq-take recent limit))
    session))

(defun che-bot-channel-flush (adapter)
  "Deliver ADAPTER's queue in order, removing only acknowledged messages.
A transport error leaves the failed message and suffix queued under stable IDs."
  (when (and (che-bot-channel-adapter-connected-p adapter)
             (not (che-bot-channel-adapter-flushing adapter)))
    (setf (che-bot-channel-adapter-flushing adapter) t)
    (unwind-protect
        (condition-case err
            (let ((remaining (length (che-bot-channel-adapter-outbox adapter))))
              (while (and (> remaining 0) (che-bot-channel-adapter-connected-p adapter))
                (let ((msg (car (che-bot-channel-adapter-outbox adapter))))
                  (when-let* ((send (che-bot-channel-adapter-send-fn adapter)))
                    (when (eq (funcall send msg) :false) (error "Delivery rejected")))
                  (che-bot-channel--commit adapter (cdr (che-bot-channel-adapter-outbox adapter))
                                           (che-bot-channel-adapter-cooldowns adapter))
                  (setf (che-bot-channel-adapter-delivered adapter)
                        (cons msg (seq-take (che-bot-channel-adapter-delivered adapter) 31)))
                  (cl-decf remaining)))
              (null (che-bot-channel-adapter-outbox adapter)))
          (error
           (setf (che-bot-channel-adapter-connected-p adapter) nil)
           (signal (car err) (cdr err))))
      (setf (che-bot-channel-adapter-flushing adapter) nil))))

(defun che-bot-channel-send (adapter group-id text &optional meta cooldowns)
  "Enqueue TEXT and META for GROUP-ID on ADAPTER with optional COOLDOWNS.
Signal backpressure before accepting a message.  Return its delivery state."
  (let* ((pending (che-bot-channel-adapter-outbox adapter))
         (msg `((id . ,(che-host-uuid "cmsg"))
                (group_id . ,group-id) (text . ,text)
                (meta . ,(or meta (che-host-empty-object))) (ts . ,(che-host-iso8601)))))
    (when (>= (length pending) (che-bot-channel-adapter-queue-limit adapter))
      (error "Channel queue full"))
    (che-bot-channel--commit adapter (append pending (list msg))
                             (or cooldowns (che-bot-channel-adapter-cooldowns adapter)))
    (che-bot-channel-flush adapter)
    (cons (cons 'delivery (if (memq msg (che-bot-channel-adapter-outbox adapter))
                              "queued" "delivered")) msg)))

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
