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

(defun che-llm-anthropic--content-to-blocks (content)
  "Convert string or `che-content-part' list CONTENT into Anthropic blocks.
Preserves `image' parts as base64 image blocks instead of flattening."
  (cond
   ((stringp content)
    (if (string-empty-p content) nil
      (list (list (cons 'type "text") (cons 'text content)))))
   ((listp content)
    (let ((blocks nil))
      (dolist (p content)
        (cond
         ((and (che-content-part-p p) (eq (che-content-part-type p) 'image))
          (push (list (cons 'type "image")
                      (cons 'source
                            (list (cons 'type "base64")
                                  (cons 'media_type (or (che-content-part-mime p) "image/png"))
                                  (cons 'data (or (che-content-part-data p) "")))))
                blocks))
         ((che-content-part-p p)
          (let ((txt (or (che-content-part-text p) "")))
            (unless (string-empty-p txt)
              (push (list (cons 'type "text") (cons 'text txt)) blocks))))
         ((stringp p)
          (unless (string-empty-p p)
            (push (list (cons 'type "text") (cons 'text p)) blocks)))))
      (nreverse blocks)))
   (t nil)))

(defun che-llm-anthropic--has-image-p (content)
  "Return non-nil when CONTENT contains any `image' `che-content-part'."
  (and (listp content)
       (cl-some (lambda (p)
                  (and (che-content-part-p p)
                       (eq (che-content-part-type p) 'image)))
                content)))

(defun che-llm-anthropic--thinking-budget (req)
  "Resolve Anthropic thinking token budget from REQ plist, or nil."
  (let ((explicit (plist-get req :thinking-budget))
        (effort (plist-get req :reasoning-effort)))
    (cond
     ((and (integerp explicit) (>= explicit 1024)) explicit)
     ((stringp effort)
      (pcase (downcase effort)
        ("low" 4096)
        ("medium" 10000)
        ("high" 24000)
        ("xhigh" 32000)
        (_ nil)))
     (t nil))))

(defun che-llm-anthropic--format-messages (messages &optional cache-p)
  "Convert internal MESSAGES into `(system-str . api-messages-vec)'.
When CACHE-P is non-nil, marks cache breakpoints on the penultimate user turn."
  (let ((sys-parts nil)
        (out nil))
    (dolist (m messages)
      (let ((role (che-types-alist-get m 'role))
            (content (che-types-alist-get m 'content))
            (thinking (che-types-alist-get m 'thinking))
            (sig (che-types-alist-get m 'thinking-signature))
            (tcs (che-types-alist-get m 'tool-calls))
            (call-id (che-types-alist-get m 'tool-call-id)))
        (cond
         ((string= role "system")
          (push (che-llm-anthropic--content-to-text content) sys-parts))
         ((string= role "assistant")
          (let ((blocks nil)
                (txt (che-llm-anthropic--content-to-text content)))
            (when (and thinking (not (string-empty-p thinking)))
              (let ((tb (list (cons 'type "thinking")
                              (cons 'thinking thinking))))
                (when (and sig (not (string-empty-p sig)))
                  (setq tb (append tb (list (cons 'signature sig)))))
                (push tb blocks)))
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
          (let* ((tr-content (if (che-llm-anthropic--has-image-p content)
                                 (vconcat (che-llm-anthropic--content-to-blocks content))
                               (che-llm-anthropic--content-to-text content)))
                 (tr-block (list (cons 'type "tool_result")
                                 (cons 'tool_use_id (or call-id ""))
                                 (cons 'content tr-content)))
                 (prev (car out)))
            ;; Merge adjacent tool_result blocks into one role:"user" turn.
            (if (and prev
                     (string= (che-types-alist-get prev 'role) "user")
                     (vectorp (che-types-alist-get prev 'content))
                     (let ((pv (che-types-alist-get prev 'content)))
                       (and (> (length pv) 0)
                            (string= (or (che-types-alist-get (aref pv (1- (length pv))) 'type) "")
                                     "tool_result"))))
                (let ((merged (vconcat (append (che-types-alist-get prev 'content) (list tr-block)))))
                  (setcar out (list (cons 'role "user") (cons 'content merged))))
              (push (list (cons 'role "user") (cons 'content (vector tr-block))) out))))
         (t
          (let ((u-content (if (che-llm-anthropic--has-image-p content)
                               (vconcat (che-llm-anthropic--content-to-blocks content))
                             (che-llm-anthropic--content-to-text content))))
            (push (list (cons 'role "user") (cons 'content u-content)) out))))))
    (let ((ordered (nreverse out)))
      ;; Place ephemeral cache breakpoint on the penultimate user turn when enabled.
      (when cache-p
        (let ((user-indices nil)
              (idx 0))
          (dolist (msg ordered)
            (when (string= (che-types-alist-get msg 'role) "user")
              (push idx user-indices))
            (setq idx (1+ idx)))
          (when (>= (length user-indices) 2)
            (let* ((pen-idx (nth 1 user-indices))
                   (target (nth pen-idx ordered))
                   (c (che-types-alist-get target 'content))
                   (cc '((type . "ephemeral")))
                   (new-c (cond
                           ((stringp c)
                            (vector (list (cons 'type "text")
                                          (cons 'text c)
                                          (cons 'cache_control cc))))
                           ((vectorp c)
                            (let ((lst (append c nil)))
                              (when lst
                                (let* ((last-b (car (last lst)))
                                       (tagged (append last-b (list (cons 'cache_control cc)))))
                                  (setf (car (last lst)) tagged)))
                              (vconcat lst)))
                           (t c))))
              (setf (nth pen-idx ordered)
                    (list (cons 'role "user") (cons 'content new-c)))))))
      (cons (mapconcat #'identity (nreverse sys-parts) "\n\n")
            (vconcat ordered)))))

(defun che-llm-anthropic-build-request (req provider-spec)
  "Build HTTP spec plist for Anthropic `/messages' API from REQ & PROVIDER-SPEC."
  (let* ((base (string-trim-right (or (plist-get provider-spec :base-url) "") "/"))
         (model (or (plist-get req :model) (plist-get provider-spec :default-model)))
         (api-key (plist-get req :api-key))
         (cache-p (if (plist-member req :prompt-caching) (plist-get req :prompt-caching) t))
         (think-budget (che-llm-anthropic--thinking-budget req))
         (formatted (che-llm-anthropic--format-messages (plist-get req :messages) cache-p))
         (sys-str (car formatted))
         (api-msgs (cdr formatted))
         (tools (plist-get req :tools))
         (raw-max (or (plist-get req :max-tokens) 4096))
         (max-tok (if think-budget (max raw-max (+ think-budget 1024)) raw-max))
         (temp (unless think-budget (plist-get req :temperature)))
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
      (setq payload
            (cons (cons 'system
                        (if cache-p
                            (vector (list (cons 'type "text")
                                          (cons 'text sys-str)
                                          (cons 'cache_control '((type . "ephemeral")))))
                          sys-str))
                  payload)))
    (when think-budget
      (setq payload
            (cons (cons 'thinking
                        (list (cons 'type "enabled")
                              (cons 'budget_tokens think-budget)))
                  payload)))
    (when temp
      (setq payload (cons (cons 'temperature temp) payload)))
    (when (and tools (> (length tools) 0))
      (let* ((last-i (1- (length tools)))
             (idx 0)
             (tvec
              (vconcat
               (mapcar (lambda (tl)
                         (let* ((is-last (= idx last-i))
                                (obj (list (cons 'name (che-tool-name tl))
                                           (cons 'description (che-tool-description tl))
                                           (cons 'input_schema
                                                 (or (che-tool-parameters-schema tl)
                                                     (che-host-empty-object))))))
                           (setq idx (1+ idx))
                           (if (and cache-p is-last)
                               (append obj (list (cons 'cache_control '((type . "ephemeral")))))
                             obj)))
                       tools))))
        (setq payload (cons (cons 'tools tvec) payload))))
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
        (sig-acc nil)
        (blocks (make-hash-table :test 'eql))
        (finish-reason nil)
        (usage (che-usage-create))
        (fresh-input 0)
        (stream-completed nil)
        (done-sent nil))
    (cl-labels
        ((mark-ttft ()
           (unless ttft-ms
             (setq ttft-ms (- (che-host-now-ms) started-ms))))
         (merge-usage (u)
           (when (consp u)
             ;; Input, cache creation and cache reads are disjoint counters.
             ;; SSE deltas can repeat counters or omit all but output tokens.
             (let ((fresh (che-types-alist-get u 'input_tokens))
                   (out (che-types-alist-get u 'output_tokens))
                   (read (che-types-alist-get u 'cache_read_input_tokens))
                   (write (che-types-alist-get u 'cache_creation_input_tokens)))
               (when (integerp fresh) (setq fresh-input fresh))
               (when (integerp out) (setf (che-usage-output usage) out))
               (when (integerp read)
                 (setf (che-usage-cache-read usage) read
                       (che-usage-cache-reported-p usage) t))
               (when (integerp write) (setf (che-usage-cache-write usage) write))
               (setf (che-usage-known-p usage) t
                     (che-usage-input usage) (+ fresh-input (che-usage-cache-read usage)
                                                (che-usage-cache-write usage))))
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
                  ((string= dtype "signature_delta")
                   (when-let* ((sg (che-types-alist-get delta 'signature)))
                     (push sg sig-acc)))
                  ((string= dtype "input_json_delta")
                   (when-let* ((pj (che-types-alist-get delta 'partial_json))
                               (slot (gethash idx blocks)))
                     (plist-put slot :args (cons pj (plist-get slot :args))))))))
              ((string= ev "message_delta")
               (when-let* ((delta (che-types-alist-get json 'delta))
                           (sr (che-types-alist-get delta 'stop_reason)))
                 (unless (eq sr :null)
                   (setq finish-reason sr
                         stream-completed t)))
               (when-let* ((u (che-types-alist-get json 'usage)))
                 (merge-usage u)))
              ((string= ev "message_stop")
               (setq stream-completed t)))))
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
             (if (and (not stream-completed) (not finish-reason))
                 (when-let* ((cb (plist-get callbacks :on-error)))
                   (funcall cb (list :type 'network-error
                                     :message "Premature EOF: Anthropic SSE stream terminated before message_stop")))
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
                      (sig-str (apply #'concat (nreverse sig-acc)))
                      (text-str (apply #'concat (nreverse text-acc)))
                      (thinking-ms (if (and thinking-start-ms thinking-end-ms)
                                       (max 1 (- thinking-end-ms thinking-start-ms))
                                     0))
                      (res (list :text text-str
                                 :thinking thinking-str
                                 :thinking-signature (unless (string-empty-p sig-str) sig-str)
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

(provide 'che-llm-anthropic)
;;; che-llm-anthropic.el ends here
