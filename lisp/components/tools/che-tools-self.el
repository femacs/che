;;; che-tools-self.el --- Self-awareness and self-operation agent tools -*- lexical-binding: t; -*-

;;; Commentary:
;; Exposes `self_inspect' and `self_operate' directly as first-class tools so
;; both LLM turns and offline operator commands act through the exact same
;; `che-self-model' action pipeline.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-self-model)

(defun che-tools-self-inspect (call-id args ctx-plist done-fn)
  "Execute `self_inspect' tool for CALL-ID with ARGS and CTX-PLIST."
  (condition-case err
      (let* ((kernel (plist-get ctx-plist :kernel))
             (registry (plist-get ctx-plist :self-registry))
             (scope-raw (or (che-types-alist-get args 'scope) "assembly"))
             (scope (if (symbolp scope-raw) scope-raw (intern scope-raw)))
             (target (che-types-alist-get args 'target))
             (limit (che-types-alist-get args 'limit))
             (offset (che-types-alist-get args 'offset))
             (res (che-self-inspect
                   kernel registry scope
                   (list :target target
                         :limit limit
                         :offset offset
                         :session (plist-get ctx-plist :session)
                         :policy-eval-fn (plist-get ctx-plist :policy-eval-fn)))))
        (funcall done-fn
                 (che-tool-result-create
                  :call-id call-id :name "self_inspect" :ok t
                  :content (che-host-json-encode res))))
    (error
     (funcall done-fn
              (che-tool-result-create
               :call-id call-id :name "self_inspect" :ok nil
               :content (format "self_inspect error: %s" (error-message-string err)))))))

(defun che-tools-self-operate (call-id args ctx-plist done-fn)
  "Execute `self_operate' tool for CALL-ID with ARGS and CTX-PLIST."
  (condition-case err
      (let* ((kernel (plist-get ctx-plist :kernel))
             (registry (plist-get ctx-plist :self-registry))
             (name (or (che-types-alist-get args 'action)
                       (che-types-alist-get args 'name)
                       ""))
             (target (che-types-alist-get args 'target))
             (params (che-types-alist-get args 'params))
             (reason (or (che-types-alist-get args 'reason) "Agent self-operation"))
             (sess (plist-get ctx-plist :session))
             (actor (or (plist-get ctx-plist :actor)
                        (list :kind 'agent
                              :id "loop"
                              :generation (if sess (che-session-takeover-generation sess) 0))))
             (res (che-self-operate
                   kernel registry
                   (list :name name
                         :target target
                         :params params
                         :reason reason
                         :actor actor
                         :session sess
                         :allow-self-evolve (plist-get ctx-plist :allow-self-evolve)
                         :authorize-fn (plist-get ctx-plist :self-authorize-fn))))
             (ok (eq (plist-get res :ok) t))
             (payload `((ok . ,(if ok t :false))
                        (result_state . ,(symbol-name (or (plist-get res :result-state) 'unknown)))
                        (output . ,(or (plist-get res :output) :null))
                        (error . ,(or (plist-get res :error) :null)))))
        (funcall done-fn
                 (che-tool-result-create
                  :call-id call-id :name "self_operate" :ok ok
                  :content (che-host-json-encode payload))))
    (error
     (funcall done-fn
              (che-tool-result-create
               :call-id call-id :name "self_operate" :ok nil
               :content (format "self_operate error: %s" (error-message-string err)))))))

(provide 'che-tools-self)
;;; che-tools-self.el ends here
