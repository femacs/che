;;; che-tools-memory.el --- Profile-isolated 3-layer memory agent tool -*- lexical-binding: t; -*-

;;; Commentary:
;; Exposes the `memory' tool (`save', `search', `list', `delete',
;; `rebuild_index', `decay') bound to the caller's isolated profile runtime.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-memory)

(defun che-tools-memory-run (call-id args ctx-plist done-fn)
  "Execute `memory' tool for CALL-ID with ARGS, CTX-PLIST, and DONE-FN."
  (condition-case err
      (let* ((op (or (che-types-alist-get args 'op) "search"))
             (ctx-profile (plist-get ctx-plist :profile))
             (req-profile (che-types-alist-get args 'profile))
             (_guard (when (and ctx-profile req-profile (not (string= ctx-profile req-profile)))
                       (error "Cross-profile memory access denied (%s -> %s)" ctx-profile req-profile)))
             (profile (or ctx-profile req-profile "default"))
             (root (plist-get ctx-plist :root-dir))
             (layer (or (che-types-alist-get args 'layer) "notes"))
             (text (or (che-types-alist-get args 'text) ""))
             (query (or (che-types-alist-get args 'query) ""))
             (id (che-types-alist-get args 'id))
             (limit (or (che-types-alist-get args 'limit) 20)))
        (pcase op
          ("save"
           (che-memory-save
            profile layer text
            (list :root root :id id :tags (che-types-alist-get args 'tags)
                  :importance (che-types-alist-get args 'importance))
            (lambda (res)
              (funcall done-fn
                       (che-tool-result-create
                        :call-id call-id :name "memory"
                        :ok (and (plist-get res :ok) t)
                        :content (che-host-json-encode
                                  `((ok . ,(if (plist-get res :ok) t :false))
                                    (id . ,(or (plist-get res :id) :null))
                                    (error . ,(or (plist-get res :error) :null)))))))))
          ("search"
           (che-memory-search
            profile query (list :root root :limit limit)
            (lambda (res)
              (funcall done-fn
                       (che-tool-result-create
                        :call-id call-id :name "memory" :ok t
                        :content (che-host-json-encode
                                  `((backend . ,(symbol-name (or (plist-get res :backend) 'elisp)))
                                    (hits . ,(vconcat (plist-get res :hits))))))))))
          ("list"
           (let ((rows (che-memory-list
                        profile (che-types-alist-get args 'layer) root)))
             (funcall done-fn
                      (che-tool-result-create
                       :call-id call-id :name "memory" :ok t
                       :content (che-host-json-encode `((items . ,(vconcat rows))))))))
          ("delete"
           (che-memory-delete
            profile (or id "") root
            (lambda (res)
              (funcall done-fn
                       (che-tool-result-create
                        :call-id call-id :name "memory" :ok t
                        :content (che-host-json-encode
                                  `((ok . ,(if (plist-get res :ok) t :false))
                                    (id . ,(plist-get res :id)))))))))
          ("rebuild_index"
           (che-memory-rebuild-index
            profile root
            (lambda (res)
              (funcall done-fn
                       (che-tool-result-create
                        :call-id call-id :name "memory"
                        :ok (and (plist-get res :ok) t)
                        :content (che-host-json-encode
                                  `((ok . ,(if (plist-get res :ok) t :false))
                                    (count . ,(or (plist-get res :count) 0)))))))))
          ("decay"
           (che-memory-decay
            profile root (che-types-alist-get args 'threshold) nil
            (lambda (res)
              (funcall done-fn
                       (che-tool-result-create
                        :call-id call-id :name "memory" :ok t
                        :content (che-host-json-encode
                                  `((ok . t)
                                    (kept . ,(or (plist-get res :kept) 0))
                                    (pruned . ,(or (plist-get res :pruned) 0)))))))))
          (_
           (funcall done-fn
                    (che-tool-result-create
                     :call-id call-id :name "memory" :ok nil
                     :content (format "Unknown memory op: %s" op))))))
    (error
     (funcall done-fn
              (che-tool-result-create
               :call-id call-id :name "memory" :ok nil
               :content (format "memory error: %s" (error-message-string err)))))))

(provide 'che-tools-memory)
;;; che-tools-memory.el ends here
