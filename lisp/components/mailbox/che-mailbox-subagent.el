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
(require 'che-context)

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
      (let* ((parent-pref (or (plist-get opts :parent-prefix-opts)
                              (list :rules (plist-get opts :rules)
                                    :skills (plist-get opts :skills)
                                    :custom-system (plist-get opts :custom-system)
                                    :tools (ignore-errors (che-kernel-call ctx 'tools 'list)))))
             (parent-prefix-res (che-context-build-prefix parent-pref))
             (child-sess
              (if (and (eq mode 'prefix-fork) parent-sess (che-session-head-id parent-sess))
                  (che-session-fork parent-sess (che-session-head-id parent-sess)
                                    (format "subagent-fork-d%d" depth))
                (che-session-create
                 :profile profile :cwd cwd :root root-dir
                 :provider (or (plist-get opts :provider)
                               (and parent-sess (che-session-provider parent-sess)))
                 :model (or (plist-get opts :model)
                            (and parent-sess (che-session-model parent-sess)))
                 :approve-mode (if parent-sess (che-session-approve-mode parent-sess) 'auto-workspace)
                 :title (format "subagent-%s-d%d" mode depth))))
             (child-id (che-session-id child-sess))
             (prefix-hash (plist-get parent-prefix-res :sha256))
             (child-handle nil))
        (setf (che-session-runtime-meta child-sess)
              (plist-put (che-session-runtime-meta child-sess) :depth depth))
        (setf (che-session-runtime-meta child-sess)
              (plist-put (che-session-runtime-meta child-sess) :prefix-hash prefix-hash))
        (setq child-handle
              (che-kernel-call
               ctx 'loop 'run
               (list :kernel ctx
                     :session child-sess
                     :prompt prompt
                     :provider (or (plist-get opts :provider)
                                   (and parent-sess (che-session-provider parent-sess)
                                        (symbol-name (che-session-provider parent-sess)))
                                   "openai")
                     :model (or (plist-get opts :model)
                                (and parent-sess (che-session-model parent-sess)))
                     :api-key (plist-get opts :api-key)
                     :base-url (plist-get opts :base-url)
                     :protocol (plist-get opts :protocol)
                     :profile profile
                     :cwd cwd
                     :rules (if (eq mode 'prefix-fork)
                                (plist-get parent-pref :rules)
                              (plist-get opts :rules))
                     :skills (if (eq mode 'prefix-fork)
                                 (plist-get parent-pref :skills)
                               (plist-get opts :skills))
                     :custom-system (if (eq mode 'prefix-fork)
                                        (plist-get parent-pref :custom-system)
                                      (plist-get opts :custom-system))
                     :on-done (lambda (res)
                                (remhash child-id che-subagent--active)
                                (funcall done-fn
                                         (list :ok (eq (plist-get res :status) 'done)
                                               :child-id child-id
                                               :depth depth
                                               :mode mode
                                               :prefix-hash prefix-hash
                                               :status (plist-get res :status)
                                               :answer (plist-get res :answer)
                                               :error (plist-get res :error)))))))
        (puthash child-id child-handle che-subagent--active)
        (when-let* ((pid (and parent-sess (che-session-id parent-sess))))
          (che-kernel-on
           ctx 'run_aborted
           (lambda (ev)
             (when (equal (plist-get ev :session-id) pid)
               (when-let* ((h (gethash child-id che-subagent--active)))
                 (funcall (plist-get h :abort)))))))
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
