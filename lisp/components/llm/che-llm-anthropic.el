;;; che-llm-anthropic.el --- Anthropic Messages streaming codec -*- lexical-binding: t; -*-

;;; Commentary:
;; Request serializer and incremental SSE stream parser for Anthropic `/messages'
;; compatible endpoints.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)

(defun che-llm-anthropic--content-to-text (content)
  "Flatten string or `che-content-part' list CONTENT to plain string."
  (cond
   ((stringp content) content)
   ((listp content)
    (mapconcat
     (lambda (p)
       (if (che-content-part-p p)
           (or (che-content-part-text p) "")
         (format "%s" (or p ""))))
     content
     ""))
   (t "")))

(defun che-llm-anthropic--format-messages (messages)
  "Convert internal MESSAGES into `(system-str . api-messages-vec)'."
  (let ((sys-parts nil)
        (out nil))
    (dolist (m messages)
      (let ((role (che-types-alist-get m 'role))
            (content (che-types-alist-get m 'content))
            (tcs (che-types-alist-get m 'tool-calls))
            (call-id (che-types-alist-get m 'tool-call-id)))
        (cond
         ((string= role "system")
          (push (che-llm-anthropic--content-to-text content) sys-parts))
         ((string= role "assistant")
          (let ((blocks nil)
                (txt (che-llm-anthropic--content-to-text content)))
            (unless (string-empty-p txt)
              (push (list (cons 'type "text") (cons 'text txt)) blocks))
            (dolist (tc tcs)
              (push (list (cons 'type "tool_use")
                          (cons 'id (che-tool-call-id tc))
                          (cons 'name (che-tool-call-name tc))
                          (cons 'input (or (che-tool-call-arguments tc)
                                           (che-host-empty-object))))
                    blocks))
            (push (list (cons 'role "assistant")
                        (cons 'content (vconcat (nreverse blocks))))
                  out)))
         ((string= role "tool")
          (push (list (cons 'role "user")
                      (cons 'content
                            (vector
                             (list (cons 'type "tool_result")
                                   (cons 'tool_use_id (or call-id ""))
                                   (cons 'content (che-llm-anthropic--content-to-text content))))))
                out))
         (t
          (push (list (cons 'role "user")
                      (cons 'content (che-llm-anthropic--content-to-text content)))
                out)))))
    (cons (mapconcat #'identity (nreverse sys-parts) "\n\n")
          (vconcat (nreverse out)))))

(defun che-llm-anthropic-build-request (req provider-spec)
  "Build HTTP spec plist for Anthropic `/messages' API from REQ & PROVIDER-SPEC."
  (let* ((base (string-trim-right (or (plist-get provider-spec :base-url) "") "/"))
         (model (or (plist-get req :model) (plist-get provider-spec :default-model)))
         (api-key (plist-get req :api-key))
         (formatted (che-llm-anthropic--format-messages (plist-get req :messages)))
         (sys-str (car formatted))
         (api-msgs (cdr formatted))
         (tools (plist-get req :tools))
         (max-tok (or (plist-get req :max-tokens) 4096))
         (temp (plist-get req :temperature))
         (headers (append
                   (list (cons "Content-Type" "application/json")
                         (cons "Accept" "text/event-stream")
                         (cons "anthropic-version"
                               (or (plist-get provider-spec :anthropic-version) "2023-06-01")))
                   (when (and (stringp api-key) (not (string-empty-p api-key)))
                     (list (cons "x-api-key" api-key)))
                   (plist-get req :extra-headers)
                   (plist-get provider-spec :extra-headers)))
         (payload (list (cons 'model model)
                        (cons 'max_tokens max-tok)
                        (cons 'stream t)
                        (cons 'messages api-msgs))))
    (unless (string-empty-p sys-str)
      (setq payload (cons (cons 'system sys-str) payload)))
    (when temp
      (setq payload (cons (cons 'temperature temp) payload)))
    (when (and tools (> (length tools) 0))
      (setq payload
            (cons (cons 'tools
                        (vconcat
                         (mapcar (lambda (tl)
                                   (list (cons 'name (che-tool-name tl))
                                         (cons 'description (che-tool-description tl))
                                         (cons 'input_schema
                                               (or (che-tool-parameters-schema tl)
                                                   (che-host-empty-object)))))
                                 tools)))
                  payload)))
    (list :url (concat base "/messages")
          :method "POST"
          :headers headers
          :body (che-host-json-encode (nreverse payload))
          :first-byte-timeout (or (plist-get req :first-byte-timeout) 45)
          :idle-timeout (or (plist-get req :idle-timeout) 30))))

(defun che-llm-anthropic-make-stream-parser (callbacks)
  "Create incremental Anthropic SSE parser invoking CALLBACKS."
  (let ((buf "")
        (started-ms (che-host-now-ms))
        (ttft-ms nil)
        (thinking-start-ms nil)
        (thinking-end-ms nil)
        (text-acc nil)
        (thinking-acc nil)
        (blocks (make-hash-table :test 'eql))
        (finish-reason nil)
        (usage (che-usage-create))
        (done-sent nil))
    (cl-labels
        ((mark-ttft ()
           (unless ttft-ms
             (setq ttft-ms (- (che-host-now-ms) started-ms))))
         (merge-usage (u)
           (when (listp u)
             (setf (che-usage-known-p usage) t)
             (when-let* ((v (che-types-alist-get u 'input_tokens)))
               (setf (che-usage-input usage) v))
             (when-let* ((v (che-types-alist-get u 'output_tokens)))
               (setf (che-usage-output usage) v))
             (when-let* ((v (che-types-alist-get u 'cache_read_input_tokens)))
               (setf (che-usage-cache-read usage) v))
             (when-let* ((v (che-types-alist-get u 'cache_creation_input_tokens)))
               (setf (che-usage-cache-write usage) v))
             (when-let* ((cb (plist-get callbacks :on-usage)))
               (funcall cb usage))))
         (handle-event (json)
           (let ((ev (che-types-alist-get json 'type)))
             (cond
              ((string= ev "error")
               (let ((err (che-types-alist-get json 'error)))
                 (when-let* ((cb (plist-get callbacks :on-error)))
                   (funcall cb (list :type 'api-error
                                     :message (or (and (listp err)
                                                       (che-types-alist-get err 'message))
                                                  (format "%S" json)))))))
              ((string= ev "message_start")
               (when-let* ((msg (che-types-alist-get json 'message))
                           (u (che-types-alist-get msg 'usage)))
                 (merge-usage u)))
              ((string= ev "content_block_start")
               (let* ((idx (or (che-types-alist-get json 'index) 0))
                      (cb-obj (che-types-alist-get json 'content_block))
                      (btype (and (listp cb-obj) (che-types-alist-get cb-obj 'type))))
                 (when (string= btype "tool_use")
                   (mark-ttft)
                   (puthash idx
                            (list :id (or (che-types-alist-get cb-obj 'id) (che-host-uuid "call"))
                                  :name (or (che-types-alist-get cb-obj 'name) "")
                                  :args nil)
                            blocks))))
              ((string= ev "content_block_delta")
               (let* ((idx (or (che-types-alist-get json 'index) 0))
                      (delta (che-types-alist-get json 'delta))
                      (dtype (and (listp delta) (che-types-alist-get delta 'type))))
                 (cond
                  ((string= dtype "text_delta")
                   (when-let* ((txt (che-types-alist-get delta 'text)))
                     (mark-ttft)
                     (push txt text-acc)
                     (when-let* ((cb (plist-get callbacks :on-text)))
                       (funcall cb txt))))
                  ((string= dtype "thinking_delta")
                   (when-let* ((th (che-types-alist-get delta 'thinking)))
                     (mark-ttft)
                     (unless thinking-start-ms
                       (setq thinking-start-ms (che-host-now-ms)))
                     (setq thinking-end-ms (che-host-now-ms))
                     (push th thinking-acc)
                     (when-let* ((cb (plist-get callbacks :on-thinking)))
                       (funcall cb th))))
                  ((string= dtype "input_json_delta")
                   (when-let* ((pj (che-types-alist-get delta 'partial_json))
                               (slot (gethash idx blocks)))
                     (plist-put slot :args (cons pj (plist-get slot :args))))))))
              ((string= ev "message_delta")
               (when-let* ((delta (che-types-alist-get json 'delta))
                           (sr (che-types-alist-get delta 'stop_reason)))
                 (unless (eq sr :null)
                   (setq finish-reason sr)))
               (when-let* ((u (che-types-alist-get json 'usage)))
                 (merge-usage u))))))
         (process-line (line)
           (let ((trimmed (string-trim-right line "\r")))
             (when (string-prefix-p "data:" trimmed)
               (let ((data (string-trim-left (substring trimmed 5))))
                 (unless (or (string-empty-p data) (string= data "[DONE]"))
                   (condition-case nil
                       (let ((json (che-host-json-decode data)))
                         (when (listp json)
                           (handle-event json)))
                     (error nil)))))))
         (finalize ()
           (unless done-sent
             (setq done-sent t)
             (let* ((indices (let ((ks nil))
                               (maphash (lambda (k _v) (push k ks)) blocks)
                               (sort ks #'<)))
                    (tool-calls
                     (mapcar
                      (lambda (idx)
                        (let* ((slot (gethash idx blocks))
                               (raw (apply #'concat (nreverse (plist-get slot :args))))
                               (parsed (condition-case nil
                                           (if (string-empty-p raw)
                                               nil
                                             (che-host-json-decode raw))
                                         (error nil))))
                          (che-tool-call-create
                           :id (plist-get slot :id)
                           :name (plist-get slot :name)
                           :arguments parsed
                           :raw-arguments raw)))
                      indices))
                    (thinking-str (apply #'concat (nreverse thinking-acc)))
                    (text-str (apply #'concat (nreverse text-acc)))
                    (thinking-ms (if (and thinking-start-ms thinking-end-ms)
                                     (max 1 (- thinking-end-ms thinking-start-ms))
                                   0))
                    (res (list :text text-str
                               :thinking thinking-str
                               :thinking-ms thinking-ms
                               :thinking-chars (length thinking-str)
                               :tool-calls tool-calls
                               :finish-reason (or finish-reason
                                                  (if tool-calls "tool_use" "end_turn"))
                               :usage usage
                               :ttft-ms (or ttft-ms (- (che-host-now-ms) started-ms))
                               :elapsed-ms (- (che-host-now-ms) started-ms))))
               (when-let* ((cb (plist-get callbacks :on-done)))
                 (funcall cb res))
               res))))
      (list
       :feed
       (lambda (chunk)
         (setq buf (concat buf chunk))
         (let ((pos 0))
           (while (string-match "\n" buf pos)
             (let ((line (substring buf pos (match-beginning 0))))
               (setq pos (match-end 0))
               (process-line line)))
           (setq buf (substring buf pos))))
       :finish
       (lambda ()
         (when (not (string-empty-p buf))
           (process-line buf)
           (setq buf ""))
         (finalize))))))

(provide 'che-llm-anthropic)
;;; che-llm-anthropic.el ends here
