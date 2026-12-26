;;; che-tools-agent.el --- Multi-agent subagent and send_message tools -*- lexical-binding: t; -*-

;;; Commentary:
;; Implements `subagent' (with `fresh' and SHA-256 `prefix-fork') and
;; `send_message' (`che-mailbox') tools without circular component edges.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-session)
(require 'che-mailbox)

(defun che-tools-agent-subagent (call-id args ctx-plist done-fn)
  "Execute `subagent' tool spawning a bounded fresh or prefix-fork child."
  (let* ((kernel (plist-get ctx-plist :kernel))
         (parent-sess (plist-get ctx-plist :session))
         (prompt (or (che-types-alist-get args 'prompt) ""))
         (mode (or (che-types-alist-get args 'mode) "fresh"))
         (depth (or (and parent-sess
                         (plist-get (che-session-runtime-meta parent-sess) :depth))
                    0)))
    (cond
     ((not kernel)
      (funcall done-fn
               (che-tool-result-create
                :call-id call-id :name "subagent" :ok nil
                :content "subagent requires active kernel context"))
      (list :cancel #'ignore))
     ((not (member mode '("fresh" "prefix-fork")))
      (funcall done-fn
               (che-tool-result-create
                :call-id call-id :name "subagent" :ok nil
                :content "Expected fresh or prefix-fork mode"))
      (list :cancel #'ignore))
     ((string-empty-p (string-trim prompt))
      (funcall done-fn
               (che-tool-result-create
                :call-id call-id :name "subagent" :ok nil
                :content "subagent requires non-empty `prompt'"))
      (list :cancel #'ignore))
     (t
      (let ((h
             (che-mailbox-spawn-subagent
              kernel
              (append (list :parent-session parent-sess
                            :prompt prompt :mode mode :depth depth
                            :cwd (plist-get ctx-plist :cwd)
                            :profile (plist-get ctx-plist :profile)
                            :root-dir (plist-get ctx-plist :root-dir))
                      (plist-get ctx-plist :child-options))
              (lambda (res)
                (funcall done-fn
                         (che-tool-result-create
                          :call-id call-id :name "subagent"
                          :ok (eq (plist-get res :ok) t)
                          :content (che-host-json-encode
                                    `((child_id . ,(or (plist-get res :child-id) :null))
                                      (mode . ,(format "%s" (or (plist-get res :mode) mode)))
                                      (depth . ,(or (plist-get res :depth) (1+ depth)))
                                      (prefix_hash . ,(or (plist-get res :prefix-hash) :null))
                                      (status . ,(format "%s" (plist-get res :status)))
                                      (answer . ,(or (plist-get res :answer) ""))
                                      (error . ,(or (plist-get res :error) :null))))))))))
        (list :cancel (lambda ()
                        (when-let* ((ab (plist-get h :abort)))
                          (funcall ab)))))))))

(defun che-tools-agent-send-message (call-id args ctx-plist done-fn)
  "Execute `send_message' tool delivering to `local://' or `acp://' target."
  (let* ((sess (plist-get ctx-plist :session))
         (profile (or (plist-get ctx-plist :profile)
                      (and sess (che-session-profile sess))
                      "default"))
         (root (and sess (plist-get (che-session-runtime-meta sess) :root)))
         (from (if sess (format "local://%s" (che-session-id sess)) "local://agent"))
         (to (or (che-types-alist-get args 'to) ""))
         (mode (let ((m (or (che-types-alist-get args 'mode) "queue")))
                 (if (symbolp m) m (intern m))))
         (text (or (che-types-alist-get args 'text) ""))
         (res (che-mailbox-send
               (list :profile profile :root root :from from :to to :mode mode :text text))))
    (funcall done-fn
             (che-tool-result-create
              :call-id call-id :name "send_message" :ok t
              :content (che-host-json-encode
                        `((id . ,(plist-get res :id))
                          (to . ,to)
                          (delivered . ,(if (plist-get res :delivered) t :false))
                          (mode . ,(symbol-name (plist-get res :mode)))))))))

(provide 'che-tools-agent)
;;; che-tools-agent.el ends here
