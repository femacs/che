;;; che-llm-openai.el --- OpenAI Chat Completions & Responses streaming codec -*- lexical-binding: t; -*-

;;; Commentary:
;; Builds clean HTTP requests (omitting unset optional fields) and parses SSE
;; streams incrementally for OpenAI-compatible Chat Completions and Responses APIs.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)

(defun che-llm-openai--maybe-put (alist key val)
  "Prepend (KEY . VAL) to ALIST when VAL is non-nil."
  (if (null val) alist (cons (cons key val) alist)))

(defun che-llm-openai--content-to-text (content)
  "Extract plain text from string or `che-content-part' list CONTENT."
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

(defun che-llm-openai--has-image-p (content)
  "Return non-nil when CONTENT contains any `image' `che-content-part'."
  (and (listp content)
       (cl-some (lambda (p)
                  (and (che-content-part-p p)
                       (eq (che-content-part-type p) 'image)))
                content)))

(defun che-llm-openai--format-chat-content (content)
  "Format string or multimodal `che-content-part' list for Chat Completions."
  (if (not (che-llm-openai--has-image-p content))
      (che-llm-openai--content-to-text content)
    (vconcat
     (delq nil
           (mapcar
            (lambda (p)
              (cond
               ((and (che-content-part-p p) (eq (che-content-part-type p) 'image))
                (let ((url (format "data:%s;base64,%s"
                                   (or (che-content-part-mime p) "image/png")
                                   (or (che-content-part-data p) ""))))
                  (list (cons 'type "image_url")
                        (cons 'image_url (list (cons 'url url))))))
               ((che-content-part-p p)
                (list (cons 'type "text") (cons 'text (or (che-content-part-text p) ""))))
               ((stringp p)
                (list (cons 'type "text") (cons 'text p)))))
            content)))))

(defun che-llm-openai--format-responses-content (content)
  "Format string or multimodal `che-content-part' list for Responses API."
  (if (not (che-llm-openai--has-image-p content))
      (che-llm-openai--content-to-text content)
    (vconcat
     (delq nil
           (mapcar
            (lambda (p)
              (cond
               ((and (che-content-part-p p) (eq (che-content-part-type p) 'image))
                (let ((url (format "data:%s;base64,%s"
                                   (or (che-content-part-mime p) "image/png")
                                   (or (che-content-part-data p) ""))))
                  (list (cons 'type "input_image")
                        (cons 'image_url url))))
               ((che-content-part-p p)
                (list (cons 'type "input_text") (cons 'text (or (che-content-part-text p) ""))))
               ((stringp p)
                (list (cons 'type "input_text") (cons 'text p)))))
            content)))))

(defun che-llm-openai--format-tool-calls (tool-calls)
  "Convert list of `che-tool-call' structs into OpenAI API JSON vector."
  (vconcat
   (mapcar
    (lambda (tc)
      (list (cons 'id (che-tool-call-id tc))
            (cons 'type "function")
            (cons 'function
                  (list (cons 'name (che-tool-call-name tc))
                        (cons 'arguments
                              (or (che-tool-call-raw-arguments tc)
                                  (che-host-json-encode
                                   (or (che-tool-call-arguments tc)
                                       (che-host-empty-object)))))))))
    tool-calls)))

(defun che-llm-openai--format-messages (messages provider-opts)
  "Convert internal MESSAGES list into OpenAI wire vector using PROVIDER-OPTS."
  (let ((replay-policy (plist-get provider-opts :reasoning-replay))
        (out nil))
    (dolist (m messages)
      (let* ((role (che-types-alist-get m 'role))
             (content (che-types-alist-get m 'content))
             (thinking (che-types-alist-get m 'thinking))
             (tcs (che-types-alist-get m 'tool-calls))
             (call-id (che-types-alist-get m 'tool-call-id))
             (obj (list (cons 'role role))))
        (cond
         ((string= role "assistant")
          (let ((txt (che-llm-openai--content-to-text content)))
            (setq obj (cons (cons 'content (if (and (string-empty-p txt) tcs) :null txt))
                            obj)))
          (when tcs
            (setq obj (cons (cons 'tool_calls (che-llm-openai--format-tool-calls tcs))
                            obj)))
          (when (and thinking (not (string-empty-p thinking))
                     (memq replay-policy '(all-assistant thinking-model)))
            (setq obj (cons (cons 'reasoning_content thinking) obj))))
         ((string= role "tool")
          (setq obj (cons (cons 'tool_call_id (or call-id "")) obj))
          (setq obj (cons (cons 'content (che-llm-openai--format-chat-content content)) obj)))
         (t
          (setq obj (cons (cons 'content (che-llm-openai--format-chat-content content)) obj))))
        (push (nreverse obj) out)))
    (vconcat (nreverse out))))

(defun che-llm-openai--format-tools (tools)
  "Convert list of `che-tool' structs into OpenAI function tool schema vector."
  (vconcat
   (mapcar
    (lambda (tl)
      (let ((tl-schema (or (che-tool-parameters-schema tl)
                           (che-host-empty-object))))
        (list (cons 'type "function")
              (cons 'function
                    (list (cons 'name (che-tool-name tl))
                          (cons 'description (che-tool-description tl))
                          (cons 'parameters tl-schema))))))
    tools)))

(defun che-llm-openai-build-chat-request (req provider-spec)
  "Build HTTP spec plist for OpenAI Chat Completions from REQ and PROVIDER-SPEC."
  (let* ((base (string-trim-right (or (plist-get provider-spec :base-url) "") "/"))
         (model (or (plist-get req :model) (plist-get provider-spec :default-model)))
         (api-key (plist-get req :api-key))
         (messages (plist-get req :messages))
         (tools (plist-get req :tools))
         (temp (plist-get req :temperature))
         (max-tok (plist-get req :max-tokens))
         (reasoning-effort (plist-get req :reasoning-effort))
         (stream-p (if (plist-member req :stream) (plist-get req :stream) t))
         (headers (append
                   (list (cons "Content-Type" "application/json")
                         (cons "Accept" "text/event-stream"))
                   (when (and (stringp api-key) (not (string-empty-p api-key)))
                     (list (cons "Authorization" (concat "Bearer " api-key))))
                   (plist-get req :extra-headers)
                   (plist-get provider-spec :extra-headers)))
         (payload (list (cons 'model model)
                        (cons 'messages (che-llm-openai--format-messages messages provider-spec)))))
    (when stream-p
      (setq payload (cons (cons 'stream t) payload))
      (unless (plist-get provider-spec :no-stream-options)
        (setq payload (cons (cons 'stream_options (list (cons 'include_usage t))) payload))))
    (when (and tools (> (length tools) 0))
      (setq payload (cons (cons 'tools (che-llm-openai--format-tools tools)) payload)))
    (setq payload (che-llm-openai--maybe-put payload 'temperature temp))
    (setq payload (che-llm-openai--maybe-put payload 'max_tokens max-tok))
    (setq payload (che-llm-openai--maybe-put payload 'reasoning_effort reasoning-effort))
    (list :url (concat base "/chat/completions")
          :method "POST"
          :headers headers
          :body (che-host-json-encode (nreverse payload))
          :first-byte-timeout (or (plist-get req :first-byte-timeout) 45)
          :idle-timeout (or (plist-get req :idle-timeout) 30))))

(defun che-llm-openai-build-responses-request (req provider-spec)
  "Build HTTP spec plist for OpenAI `/responses' endpoint with full tool roundtrip."
  (let* ((base (string-trim-right (or (plist-get provider-spec :base-url) "") "/"))
         (model (or (plist-get req :model) (plist-get provider-spec :default-model)))
         (api-key (plist-get req :api-key))
         (messages (plist-get req :messages))
         (tools (plist-get req :tools))
         (max-tok (or (plist-get req :max-output-tokens)
                      (plist-get req :max-tokens)))
         (effort (plist-get req :reasoning-effort))
         (input-items nil)
         (headers (append
                   (list (cons "Content-Type" "application/json")
                         (cons "Accept" "text/event-stream"))
                   (when (and (stringp api-key) (not (string-empty-p api-key)))
                     (list (cons "Authorization" (concat "Bearer " api-key))))
                   (plist-get req :extra-headers)
                   (plist-get provider-spec :extra-headers))))
    (dolist (m messages)
      (let ((role (che-types-alist-get m 'role))
            (content (che-types-alist-get m 'content))
            (tcs (che-types-alist-get m 'tool-calls))
            (call-id (che-types-alist-get m 'tool-call-id)))
        (cond
         ((string= role "assistant")
          (let ((txt (che-llm-openai--content-to-text content)))
            (unless (string-empty-p txt)
              (push (list (cons 'role "assistant") (cons 'content txt)) input-items)))
          (dolist (tc tcs)
            (push (list (cons 'type "function_call")
                        (cons 'call_id (che-tool-call-id tc))
                        (cons 'name (che-tool-call-name tc))
                        (cons 'arguments (or (che-tool-call-raw-arguments tc)
                                             (che-host-json-encode
                                              (or (che-tool-call-arguments tc)
                                                  (che-host-empty-object))))))
                  input-items)))
         ((string= role "tool")
          (push (list (cons 'type "function_call_output")
                      (cons 'call_id (or call-id ""))
                      (cons 'output (if (che-llm-openai--has-image-p content)
                                        (che-llm-openai--format-responses-content content)
                                      (che-llm-openai--content-to-text content))))
                input-items))
         (t
          (push (list (cons 'role role)
                      (cons 'content (che-llm-openai--format-responses-content content)))
                input-items)))))
    (let ((payload (list (cons 'model model)
                         (cons 'input (vconcat (nreverse input-items)))
                         (cons 'stream t))))
      (when (and tools (> (length tools) 0))
        (setq payload
              (cons (cons 'tools
                          (vconcat
                           (mapcar (lambda (tl)
                                     (list (cons 'type "function")
                                           (cons 'name (che-tool-name tl))
                                           (cons 'description (che-tool-description tl))
                                           (cons 'parameters (or (che-tool-parameters-schema tl)
                                                                 (che-host-empty-object)))))
                                   tools)))
                    payload)))
      (when (and (stringp effort) (not (string-empty-p effort)))
        (setq payload (cons (cons 'reasoning (list (cons 'effort effort))) payload)))
      (setq payload (che-llm-openai--maybe-put payload 'max_output_tokens max-tok))
      (list :url (concat base "/responses")
            :method "POST"
            :headers headers
            :body (che-host-json-encode (nreverse payload))
            :first-byte-timeout (or (plist-get req :first-byte-timeout) 45)
            :idle-timeout (or (plist-get req :idle-timeout) 30)))))

(defun che-llm-openai--parse-usage (u)
  "Decode OpenAI usage alist U into `che-usage' struct."
  (when (listp u)
    (let* ((pt-details (or (che-types-alist-get u 'prompt_tokens_details)
                           (che-types-alist-get u 'input_tokens_details)))
           (comp-details (or (che-types-alist-get u 'completion_tokens_details)
                             (che-types-alist-get u 'output_tokens_details)))
           (cached (or (and (listp pt-details) (che-types-alist-get pt-details 'cached_tokens))
                       (che-types-alist-get u 'prompt_cache_hit_tokens)))
           (miss (che-types-alist-get u 'prompt_cache_miss_tokens))
           (total (or (che-types-alist-get u 'prompt_tokens)
                      (che-types-alist-get u 'input_tokens)
                      (and (integerp cached) (integerp miss) (+ cached miss))))
           (out (or (che-types-alist-get u 'completion_tokens)
                    (che-types-alist-get u 'output_tokens)))
           (reasoning (and (listp comp-details) (che-types-alist-get comp-details 'reasoning_tokens)))
           (reported (and (integerp total) (integerp cached) (<= 0 cached total))))
      (che-usage-create
       :input (if (integerp total) total 0)
       :output (if (integerp out) out 0)
       :cache-read (if reported cached 0)
       :cache-reported-p reported
       :reasoning (if (integerp reasoning) reasoning 0)
       :known-p (or (integerp total) (integerp out))))))

(defun che-llm-openai-make-stream-parser (callbacks)
  "Create stateful incremental SSE parser function calling CALLBACKS.
Returns plist `(:feed fn :finish fn)'."
  (let ((buf "")
        (started-ms (che-host-now-ms))
        (ttft-ms nil)
        (thinking-start-ms nil)
        (thinking-end-ms nil)
        (text-acc nil)
        (thinking-acc nil)
        (tool-map (make-hash-table :test 'eql))
        (finish-reason nil)
        (usage (che-usage-create))
        (stream-completed nil)
        (done-sent nil))
    (cl-labels
        ((mark-ttft ()
           (unless ttft-ms
             (setq ttft-ms (- (che-host-now-ms) started-ms))))
         (handle-tool-delta (td)
           (let* ((idx (or (che-types-alist-get td 'index) 0))
                  (id (che-types-alist-get td 'id))
                  (fn-obj (che-types-alist-get td 'function))
                  (fname (and (listp fn-obj) (che-types-alist-get fn-obj 'name)))
                  (fargs (and (listp fn-obj) (che-types-alist-get fn-obj 'arguments)))
                  (slot (or (gethash idx tool-map)
                            (let ((s (list :id "" :name "" :args nil)))
                              (puthash idx s tool-map)
                              s))))
             (when (and (stringp id) (not (string-empty-p id)))
               (plist-put slot :id id))
             (when (and (stringp fname) (not (string-empty-p fname)))
               (plist-put slot :name (concat (plist-get slot :name) fname)))
             (when (and (stringp fargs) (not (string-empty-p fargs)))
               (plist-put slot :args (cons fargs (plist-get slot :args))))
             (when-let* ((cb (plist-get callbacks :on-tool-call-delta)))
               (funcall cb idx slot))))
         (handle-event-json (json)
           (let ((err (che-types-alist-get json 'error)))
             (when err
               (when-let* ((cb (plist-get callbacks :on-error)))
                 (funcall cb (list :type 'api-error
                                   :message (or (che-types-alist-get err 'message)
                                                (format "%S" err)))))))
           ;; Usage (either top-level or Responses API response.usage)
           (when-let* ((u (che-types-alist-get json 'usage)))
             (setq usage (che-llm-openai--parse-usage u))
             (when-let* ((cb (plist-get callbacks :on-usage)))
               (funcall cb usage)))
           ;; Responses API event discrimination
           (let ((ev-type (che-types-alist-get json 'type)))
             (cond
              ((and (stringp ev-type) (string= ev-type "response.output_text.delta"))
               (when-let* ((d (che-types-alist-get json 'delta)))
                 (mark-ttft)
                 (push d text-acc)
                 (when-let* ((cb (plist-get callbacks :on-text)))
                   (funcall cb d))))
              ((and (stringp ev-type)
                    (member ev-type '("response.reasoning_summary_text.delta"
                                      "response.reasoning.delta")))
               (when-let* ((d (che-types-alist-get json 'delta)))
                 (mark-ttft)
                 (unless thinking-start-ms
                   (setq thinking-start-ms (che-host-now-ms)))
                 (setq thinking-end-ms (che-host-now-ms))
                 (push d thinking-acc)
                 (when-let* ((cb (plist-get callbacks :on-thinking)))
                   (funcall cb d))))
              ((and (stringp ev-type) (string= ev-type "response.output_item.added"))
               (let* ((idx (or (che-types-alist-get json 'output_index) 0))
                      (item (che-types-alist-get json 'item)))
                 (when (and (listp item)
                            (string= (or (che-types-alist-get item 'type) "") "function_call"))
                   (mark-ttft)
                   (puthash idx
                            (list :id (or (che-types-alist-get item 'call_id)
                                          (che-types-alist-get item 'id)
                                          (che-host-uuid "call"))
                                  :name (or (che-types-alist-get item 'name) "")
                                  :args nil)
                            tool-map))))
              ((and (stringp ev-type) (string= ev-type "response.function_call_arguments.delta"))
               (let* ((idx (or (che-types-alist-get json 'output_index) 0))
                      (d (che-types-alist-get json 'delta))
                      (slot (or (gethash idx tool-map)
                                (let ((s (list :id (or (che-types-alist-get json 'call_id)
                                                       (che-host-uuid "call"))
                                               :name "" :args nil)))
                                  (puthash idx s tool-map)
                                  s))))
                 (when (and (stringp d) (not (string-empty-p d)))
                   (mark-ttft)
                   (plist-put slot :args (cons d (plist-get slot :args))))))
              ((and (stringp ev-type)
                    (member ev-type '("response.completed"
                                      "response.incomplete"
                                      "response.failed")))
               (setq stream-completed t)
               (when-let* ((resp (che-types-alist-get json 'response))
                           (ru (che-types-alist-get resp 'usage)))
                 (setq usage (che-llm-openai--parse-usage ru))))
              (t
               ;; Chat Completions choices
               (let* ((choices (che-types-alist-get json 'choices))
                      (c0 (and (listp choices) (car choices))))
                 (when (listp c0)
                   (when-let* ((fr (che-types-alist-get c0 'finish_reason)))
                     (unless (eq fr :null)
                       (setq finish-reason fr)))
                   (let* ((delta (or (che-types-alist-get c0 'delta)
                                     (che-types-alist-get c0 'message))))
                     (when (listp delta)
                       (let ((rc (or (che-types-alist-get delta 'reasoning_content)
                                     (che-types-alist-get delta 'reasoning)))
                             (ct (che-types-alist-get delta 'content))
                             (tcs (che-types-alist-get delta 'tool_calls)))
                         (when (and (stringp rc) (not (string-empty-p rc)))
                           (mark-ttft)
                           (unless thinking-start-ms
                             (setq thinking-start-ms (che-host-now-ms)))
                           (setq thinking-end-ms (che-host-now-ms))
                           (push rc thinking-acc)
                           (when-let* ((cb (plist-get callbacks :on-thinking)))
                             (funcall cb rc)))
                         (when (and (stringp ct) (not (string-empty-p ct)))
                           (mark-ttft)
                           (push ct text-acc)
                           (when-let* ((cb (plist-get callbacks :on-text)))
                             (funcall cb ct)))
                         (when (listp tcs)
                           (mark-ttft)
                           (dolist (td tcs)
                             (handle-tool-delta td))))))))))))
         (process-line (line)
           (let ((trimmed (string-trim-right line "\r")))
             (when (string-prefix-p "data:" trimmed)
               (let ((data (string-trim-left (substring trimmed 5))))
                 (cond
                  ((string= data "[DONE]")
                   (setq stream-completed t))
                  ((not (string-empty-p data))
                   (condition-case nil
                       (let ((json (che-host-json-decode data)))
                         (when (listp json)
                           (handle-event-json json)))
                     (error nil))))))))
         (finalize ()
           (unless done-sent
             (setq done-sent t)
             (if (and (not stream-completed) (not finish-reason))
                 (when-let* ((cb (plist-get callbacks :on-error)))
                   (funcall cb (list :type 'network-error
                                     :message "Premature EOF: SSE stream terminated before completion")))
               (let* ((indices (let ((ks nil))
                                 (maphash (lambda (k _v) (push k ks)) tool-map)
                                 (sort ks #'<)))
                      (tool-calls
                       (mapcar
                        (lambda (idx)
                          (let* ((slot (gethash idx tool-map))
                                 (raw (apply #'concat (nreverse (plist-get slot :args))))
                                 (parsed (condition-case nil
                                             (if (string-empty-p raw)
                                                 nil
                                               (che-host-json-decode raw))
                                           (error nil))))
                            (che-tool-call-create
                             :id (let ((id (plist-get slot :id)))
                                   (if (string-empty-p id)
                                       (che-host-uuid "call")
                                     id))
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
                                                    (if tool-calls "tool_calls" "stop"))
                                 :usage usage
                                 :ttft-ms (or ttft-ms (- (che-host-now-ms) started-ms))
                                 :elapsed-ms (- (che-host-now-ms) started-ms))))
                 (when-let* ((cb (plist-get callbacks :on-done)))
                   (funcall cb res))
                 res)))))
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

(provide 'che-llm-openai)
;;; che-llm-openai.el ends here
