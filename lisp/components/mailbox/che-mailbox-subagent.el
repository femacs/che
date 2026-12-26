;;; che-mailbox-subagent.el --- Fresh and SHA-256 prefix-fork subagent manager -*- lexical-binding: t; -*-

;;; Commentary:
;; Spawns bounded-depth (max 3) child agent runs in either `fresh' mode or
;; `prefix-fork' mode (preserving parent frozen system prefix SHA-256 identically),
;; forwarding parent abort signals cleanly without circular component edges.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)
(require 'che-session)

(defconst che-subagent-max-depth 3
  "Maximum permitted subagent nesting depth.")

(defvar che-subagent--active (make-hash-table :test 'equal)
  "Active subagent handle table keyed by run/child id.")

(defun che-subagent-spawn (ctx opts done-fn)
  "Spawn a subagent run via CTX kernel `'loop' port and call DONE-FN.
Refuses depth > `che-subagent-max-depth'."
  (let* ((depth (1+ (or (plist-get opts :depth) 0)))
         (mode (let ((m (or (plist-get opts :mode) 'fresh)))
                 (if (stringp m) (intern m) m)))
         (parent-sess (plist-get opts :parent-session))
         (prompt (or (plist-get opts :prompt) ""))
         (profile (or (plist-get opts :profile)
                      (and parent-sess (che-session-profile parent-sess))
                      "default"))
         (cwd (or (plist-get opts :cwd)
                  (and parent-sess (che-session-cwd parent-sess))
                  default-directory))
         (root-dir (or (plist-get opts :root-dir)
                       (and parent-sess
                            (plist-get (che-session-runtime-meta parent-sess) :root)))))
    (if (> depth che-subagent-max-depth)
        (progn
          (funcall done-fn
                   (list :ok nil
                         :status 'rejected
                         :error (format "Subagent nesting depth %d exceeds limit %d"
                                        depth che-subagent-max-depth)))
          (list :abort #'ignore))
      (let* ((child-sess
              (if (and (eq mode 'prefix-fork) parent-sess (che-session-head-id parent-sess))
                  (che-session-fork parent-sess (che-session-head-id parent-sess)
                                    (format "subagent-fork-d%d" depth))
                (che-session-create
                 :profile profile :cwd cwd :root root-dir
                 :provider (let ((id (or (plist-get opts :provider)
                                         (and parent-sess (che-session-provider parent-sess)))))
                             (if (stringp id) (intern id) id))
                 :model (or (plist-get opts :model)
                            (and parent-sess (che-session-model parent-sess)))
                 :approve-mode (if parent-sess (che-session-approve-mode parent-sess) 'auto-workspace)
                 :title (format "subagent-%s-d%d" mode depth))))
             (child-id (che-session-id child-sess))
             (finished nil)
             (unsubscribe nil)
             (child-handle nil))
        (setf (che-session-runtime-meta child-sess)
              (plist-put (che-session-runtime-meta child-sess) :depth depth))
        ;; Both modes inherit the same run boundary. Only history differs.
        (setq child-handle
              (che-kernel-call
               ctx 'loop 'run
               (append
                (list :kernel ctx :session child-sess :prompt prompt
                      :profile profile :cwd cwd :root-dir root-dir
                      :on-done
                      (lambda (res)
                        (unless finished
                          (setq finished t)
                          (when unsubscribe (funcall unsubscribe))
                          (remhash child-id che-subagent--active)
                          (funcall done-fn
                                   (list :ok (eq (plist-get res :status) 'done)
                                         :child-id child-id :depth depth :mode mode
                                         :prefix-hash (plist-get res :prefix-hash)
                                         :status (plist-get res :status)
                                         :answer (plist-get res :answer)
                                         :error (plist-get res :error))))))
                opts)))
        ;; A synchronous completion must not leave an orphan handle or listener.
        (unless finished
          (puthash child-id child-handle che-subagent--active)
          (when-let* ((pid (and parent-sess (che-session-id parent-sess))))
            (setq unsubscribe
                  (che-kernel-on
                   ctx 'run_aborted
                   (lambda (ev)
                     (when (and (not finished) (equal (plist-get ev :session-id) pid))
                       (funcall (plist-get child-handle :abort))))))))
        child-handle))))

(defun che-subagent-abort-all ()
  "Abort all currently tracked active subagent runs."
  (maphash (lambda (_k h)
             (when-let* ((ab (plist-get h :abort)))
               (ignore-errors (funcall ab))))
           che-subagent--active)
  (clrhash che-subagent--active)
  t)

(provide 'che-mailbox-subagent)
;;; che-mailbox-subagent.el ends here
