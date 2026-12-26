;;; che-base-daemon.el --- Headless loopback HTTP/JSON-RPC/SSE daemon -*- lexical-binding: t; -*-

;;; Commentary:
;; Binds `127.0.0.1:0', removes stale `daemon.json' entries, generates a random
;; Bearer token persisted with `0600' permissions, validates 401/413, serves
;; `POST /rpc' and `GET /events' SSE stream with periodic keepalive, and exposes
;; location-transparent `'loopback-rpc' proxy bindings that report `'unknown'
;; honestly on disconnect or write timeout without blind replay.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)
(require 'che-self-model)
(require 'che-config)
(require 'che-session)
(require 'che-telemetry)
(require 'che-loop)

(defconst che-daemon-max-body-bytes (* 2 1024 1024)
  "Maximum HTTP request body size before rejecting with HTTP 413.")

(defun che-base-daemon--events-file (profile &optional root)
  "Return path to persistent `daemon-events.jsonl' for PROFILE under ROOT."
  (expand-file-name "daemon-events.jsonl" (che-config-profile-dir profile root)))

(defun che-base-daemon--load-events (events-file cap)
  "Load trailing up to CAP persisted SSE frames from EVENTS-FILE.
Returns cons `(LAST-SEQ . RING-LIST)' (newest first)."
  (let ((last-seq 0)
        (ring nil))
    (when (file-regular-p events-file)
      (dolist (line (split-string (che-host-read-file events-file) "\n" t))
        (condition-case nil
            (let* ((obj (che-host-json-decode line))
                   (s (che-types-alist-get obj 'seq))
                   (frame (che-types-alist-get obj 'frame)))
              (when (and (integerp s) (stringp frame))
                (when (> s last-seq) (setq last-seq s))
                (push (cons s frame) ring)))
          (error nil))))
    (when (> (length ring) cap)
      (setq ring (cl-subseq ring 0 cap)))
    (cons last-seq ring)))

(defun che-base-daemon--checkpoint-events (file ring)
  "Atomically persist the current replay RING to FILE, oldest event first."
  (che-host-write-file
   file
   (concat (mapconcat (lambda (item)
                        (che-host-json-encode
                         `((seq . ,(car item)) (frame . ,(cdr item)))))
                      (reverse ring) "\n")
           "\n")
   #o600))

(defun che-base-daemon--state-file (profile &optional root)
  "Return path to `daemon.json' for PROFILE under ROOT."
  (expand-file-name "daemon.json" (che-config-profile-dir profile root)))

(defun che-base-daemon--pid ()
  "Return host process ID integer safely across Emacs and Eliscript."
  (if (fboundp 'emacs-pid) (emacs-pid) 1))

(defun che-base-daemon--process-alive-p (pid)
  "Return non-nil if integer PID refers to an active OS process (best effort)."
  (and (integerp pid) (> pid 0)
       (fboundp 'signal-process)
       (condition-case nil
           (eq (signal-process pid 0) 0)
         (error nil))))

(defun che-base-daemon--cleanup-stale-state (state-file)
  "Delete STATE-FILE if stale; error if owned by another live daemon process."
  (when (file-regular-p state-file)
    (let* ((raw (ignore-errors (che-host-read-file state-file 65536)))
           (obj (and raw (ignore-errors (che-host-json-decode raw))))
           (pid (and (listp obj) (che-types-alist-get obj 'pid))))
      (if (and (integerp pid)
               (/= pid (che-base-daemon--pid))
               (che-base-daemon--process-alive-p pid))
          (error "Daemon already running (pid %d): %s" pid state-file)
        (ignore-errors (delete-file state-file))))))

(defun che-base-daemon--send-http (conn status ctype body &optional extra-hdrs)
  "Send HTTP response with STATUS, CTYPE, BODY, and EXTRA-HDRS over CONN."
  (let* ((reason (pcase status
                   (200 "OK") (400 "Bad Request") (401 "Unauthorized")
                   (404 "Not Found") (409 "Conflict") (413 "Payload Too Large")
                   (_ "Internal Server Error")))
         (raw-body (or body ""))
         (hdr (concat (format "HTTP/1.1 %d %s\r\n" status reason)
                      (format "Content-Type: %s\r\n" ctype)
                      (format "Content-Length: %d\r\n" (string-bytes raw-body))
                      "Connection: close\r\n"
                      (or extra-hdrs "")
                      "\r\n")))
    (funcall (plist-get conn :send) (concat hdr raw-body))
    (when-let* ((p (plist-get conn :proc)))
      (ignore-errors (process-send-eof p)))
    (che-host-timer-after
     0.05
     (lambda ()
       (ignore-errors (funcall (plist-get conn :close)))))))

(defconst che-daemon-mutating-rpcs
  '("run.start" "run.steer" "run.queue" "run.cancel" "session.create" "session.rename"
    "self.operate" "schedule.add" "schedule.remove" "schedule.pause" "schedule.resume")
  "RPC methods subject to `expected_generation' fencing checks.")

(defun che-base-daemon--remember (table key value &optional limit)
  "Remember VALUE for KEY in TABLE, evicting the oldest beyond LIMIT."
  (let* ((cap (or limit 4096))
         (ring (or (gethash :fifo table)
                   (puthash :fifo (cons 0 (make-vector cap nil)) table)))
         (pos (car ring))
         (slots (cdr ring)))
    (unless (gethash key table)
      (when-let* ((old (aref slots pos))) (remhash old table))
      (aset slots pos key)
      (setcar ring (% (1+ pos) (length slots))))
    (puthash key value table)))

(defun che-base-daemon--retire (runtime sid result)
  "Release active handles for SID in RUNTIME and retain only RESULT status."
  (let* ((rid (che-run-id (plist-get result :run)))
         (runs (plist-get runtime :runs-table))
         (sessions (plist-get runtime :session-runs))
         (finished (plist-get runtime :finished-runs))
         (handle (and runs (gethash rid runs))))
    (when (and sessions handle (eq handle (gethash sid sessions)))
      (remhash sid sessions))
    (when runs (remhash rid runs))
    (when finished
      (che-base-daemon--remember finished rid (plist-get result :status) 256))))

(defun che-base-daemon--run-busy-p (h)
  "Return non-nil when run handle H is currently running."
  (and h
       (let ((st (ignore-errors (funcall (plist-get h :status)))))
         (not (memq st '(done failed cancelled error aborted max-steps))))))

(defun che-base-daemon--session-info (runtime sid &optional row)
  "Build normalized session metadata alist for SID using optional index ROW."
  (let* ((prof (plist-get runtime :profile))
         (root (plist-get runtime :root-dir))
         (meta (or row
                   (cl-find-if (lambda (r) (equal (che-types-alist-get r 'session_id) sid))
                               (che-session-list prof root))))
         (sruns (plist-get runtime :session-runs))
         (h (and sruns (gethash sid sruns)))
         (busy (che-base-daemon--run-busy-p h))
         (rid (and busy (che-run-id (plist-get h :run))))
         (sdir (expand-file-name sid (che-config-profile-subdir prof "sessions" root))))
    `((session_id . ,sid)
      (dir . ,sdir)
      (cwd . ,(or (and meta (che-types-alist-get meta 'cwd)) (plist-get runtime :cwd) ""))
      (title . ,(or (and meta (che-types-alist-get meta 'title)) :null))
      (provider . ,(or (and meta (che-types-alist-get meta 'provider)) ""))
      (model . ,(or (and meta (che-types-alist-get meta 'model)) ""))
      (updated_at . ,(or (and meta (che-types-alist-get meta 'updated_at)) :null))
      (runtime_state . ,(if busy "busy" "idle"))
      (active_run_id . ,(or rid :null))
      (live_receiver . t))))

(defun che-base-daemon--resolve-run (runtime params)
  "Resolve active run handle from PARAMS using `run_id' or `session_id'."
  (let* ((rid (che-types-alist-get params 'run_id))
         (sid (che-types-alist-get params 'session_id))
         (runs-tbl (plist-get runtime :runs-table))
         (sruns (plist-get runtime :session-runs)))
    (or (and rid runs-tbl (gethash rid runs-tbl))
        (and sid sruns (gethash sid sruns)))))

(defun che-base-daemon--parse-after-seq (path hdr)
  "Extract integer `after' sequence cursor from request PATH query or header."
  (cond
   ((string-match "[?&]after=\\([0-9]+\\)" (or path ""))
    (string-to-number (match-string 1 path)))
   ((let ((case-fold-search t))
      (string-match "Last-Event-ID:[ \t]*\\([0-9]+\\)" (or hdr "")))
    (string-to-number (match-string 1 hdr)))
   (t nil)))

(defun che-base-daemon--serialize-event (seq generation ev)
  "Serialize structured SSE event frame with SEQ, GENERATION, and EV plist."
  (let* ((etype (format "%s" (or (plist-get ev :type) "event")))
         (rid (plist-get ev :run-id))
         (sid (plist-get ev :session-id))
         (tr (plist-get ev :result))
         (payload
          (delq nil
                (list (when (plist-get ev :text) (cons 'text (plist-get ev :text)))
                      (when (plist-get ev :name) (cons 'name (plist-get ev :name)))
                      (when (plist-get ev :call-id) (cons 'call_id (plist-get ev :call-id)))
                      (when (plist-get ev :arguments) (cons 'arguments (plist-get ev :arguments)))
                      (when (plist-get ev :status) (cons 'status (format "%s" (plist-get ev :status))))
                      (when (plist-get ev :step) (cons 'step (plist-get ev :step)))
                      (when (plist-get ev :stream) (cons 'stream (format "%s" (plist-get ev :stream))))
                      (when (plist-get ev :error) (cons 'error (format "%s" (plist-get ev :error))))
                      (when (plist-get ev :summary) (cons 'summary (plist-get ev :summary)))
                      (when (plist-get ev :dropped) (cons 'dropped (plist-get ev :dropped)))
                      (when (plist-get ev :kept) (cons 'kept (plist-get ev :kept)))
                      (when (che-tool-result-p tr)
                        (cons 'result `((call_id . ,(che-tool-result-call-id tr))
                                        (name . ,(che-tool-result-name tr))
                                        (ok . ,(if (che-tool-result-ok tr) t :false))
                                        (duration_ms . ,(or (che-tool-result-duration-ms tr) 0))
                                        (content . ,(let ((c (or (che-tool-result-content tr) "")))
                                                      (if (> (length c) 2048)
                                                          (concat (substring c 0 2045) "...")
                                                        c)))))))))
         (obj `((seq . ,seq)
                (generation . ,generation)
                (type . ,etype)
                (run_id . ,(or rid :null))
                (session_id . ,(or sid :null))
                (payload . ,(or payload (che-host-empty-object))))))
    (format "id: %d\ndata: %s\n\n" seq (che-host-json-encode obj))))

(defun che-base-daemon--dispatch-rpc (runtime method params)
  "Dispatch daemon JSON-RPC METHOD with PARAMS against RUNTIME."
  (let ((prof (plist-get runtime :profile))
        (root (plist-get runtime :root-dir))
        (cwd (plist-get runtime :cwd))
        (kernel (plist-get runtime :kernel))
        (self-reg (plist-get runtime :self-registry)))
    (pcase method
      ("health"
       `((ok . t) (host . ,(symbol-name (che-host-kind)))
         (pid . ,(che-base-daemon--pid))
         (cwd . ,(or cwd ""))
         (active_runs . ,(if-let* ((runs (plist-get runtime :runs-table)))
                                (hash-table-count runs) 0))
         (version . "0.1.0")
         (profile . ,prof)
         (generation . ,(or (plist-get runtime :generation) ""))))
      ("session.create"
       (let* ((ikey (che-types-alist-get params 'idempotency_key))
              (icache (plist-get runtime :idempotency-cache))
              (ckey (and (stringp ikey) (not (string-empty-p ikey)) (cons "session.create" ikey)))
              (cached (and ckey icache (gethash ckey icache))))
         (if cached
             cached
           (let* ((prov-raw (che-types-alist-get params 'provider))
                  (prov-sym (cond ((symbolp prov-raw) prov-raw)
                                  ((and (stringp prov-raw) (not (string-empty-p prov-raw))) (intern prov-raw))
                                  (t nil)))
                  (s (che-session-create
                      :profile prof :root root
                      :cwd (or (che-types-alist-get params 'cwd) cwd)
                      :provider prov-sym
                      :model (che-types-alist-get params 'model)
                      :title (che-types-alist-get params 'title)))
                  (info (che-base-daemon--session-info
                         runtime (che-session-id s)
                         `((session_id . ,(che-session-id s))
                           (cwd . ,(che-session-cwd s))
                           (title . ,(or (che-session-title s) :null))
                           (provider . ,(if (che-session-provider s) (symbol-name (che-session-provider s)) ""))
                           (model . ,(or (che-session-model s) ""))
                           (updated_at . ,(che-host-iso8601))))))
             (when (and ckey icache) (che-base-daemon--remember icache ckey info))
             info))))
      ("session.get"
       (let* ((sid (che-types-alist-get params 'session_id))
              (sdir (and sid (expand-file-name
                              sid (che-config-profile-subdir prof "sessions" root)))))
         (if (not (and sid (file-directory-p sdir)))
             (error "Session not found: %s" sid)
           (che-base-daemon--session-info runtime sid))))
      ("session.rename"
       (let* ((sid (che-types-alist-get params 'session_id))
              (title (che-types-alist-get params 'title))
              (sdir (and sid (expand-file-name
                              sid (che-config-profile-subdir prof "sessions" root)))))
         (unless (and sid (file-directory-p sdir))
           (error "Session not found: %s" sid))
         (unless (stringp title)
           (error "session.rename requires string title"))
         (let ((s (che-session-open sdir root)))
           (che-session-rename s title)
           (che-base-daemon--session-info
            runtime sid
            `((session_id . ,(che-session-id s))
              (cwd . ,(che-session-cwd s))
              (title . ,(che-session-title s))
              (provider . ,(if (che-session-provider s) (symbol-name (che-session-provider s)) ""))
              (model . ,(or (che-session-model s) ""))
              (updated_at . ,(che-host-iso8601)))))))
      ("session.list"
       (let* ((raw-rows (che-session-list prof root))
              (enriched (mapcar (lambda (r)
                                  (che-base-daemon--session-info
                                   runtime (che-types-alist-get r 'session_id) r))
                                raw-rows))
              (total (length enriched))
              (cursor (if (integerp (che-types-alist-get params 'cursor))
                          (max 0 (che-types-alist-get params 'cursor))
                        0))
              (limit (if (integerp (che-types-alist-get params 'limit))
                         (max 1 (min 200 (che-types-alist-get params 'limit)))
                       total))
              (end (min total (+ cursor limit)))
              (slice (if (>= cursor total) nil (cl-subseq enriched cursor end)))
              (has-more (< end total)))
         `((sessions . ,(vconcat slice))
           (total . ,total)
           (cursor . ,cursor)
           (next_cursor . ,(if has-more end :null))
           (has_more . ,(if has-more t :false)))))
      ("session.page"
       (let* ((sid (che-types-alist-get params 'session_id))
              (sdir (and sid (expand-file-name
                              sid (che-config-profile-subdir prof "sessions" root))))
              (sess (and sdir (file-directory-p sdir) (che-session-open sdir root)))
              (after-arg (che-types-alist-get params 'after))
              (before-arg (che-types-alist-get params 'before))
              (cursor-arg (che-types-alist-get params 'cursor))
              (limit (max 1 (min 200 (or (che-types-alist-get params 'limit) 50))))
              (seq-fn (plist-get runtime :current-seq-fn))
              (as-of-seq (if seq-fn (funcall seq-fn) 0)))
         (if (null sess)
             (error "Session not found: %s" sid)
           (let* ((all (che-session-entries sess))
                  (total (length all))
                  (start (cond
                          ((integerp after-arg) (max 0 (1+ after-arg)))
                          ((integerp cursor-arg) (max 0 cursor-arg))
                          (t 0)))
                  (end (cond
                        ((integerp before-arg) (min total (max start before-arg)))
                        (t (min total (+ start limit)))))
                  (end (min end (+ start limit)))
                  (slice (if (>= start total) nil (cl-subseq all start end)))
                  (has-more (< end total))
                  (next (if has-more end :null)))
             `((session_id . ,sid)
               (total . ,total)
               (cursor . ,start)
               (next_cursor . ,next)
               (has_more . ,(if has-more t :false))
               (as_of_seq . ,as-of-seq)
               (entries . ,(vconcat
                            (mapcar (lambda (e)
                                      `((id . ,(che-session-entry-id e))
                                        (type . ,(symbol-name (che-session-entry-type e)))
                                        (ts . ,(che-session-entry-ts e))
                                        (payload . ,(or (che-session-entry-payload e)
                                                        (che-host-empty-object)))))
                                    slice))))))))
      ("logs.query"
       (let ((filters (list
                       :level (when-let* ((l (che-types-alist-get params 'level)))
                                (intern l))
                       :category (when-let* ((c (che-types-alist-get params 'category)))
                                   (intern c))
                       :limit (or (che-types-alist-get params 'limit) 50))))
         `((entries . ,(vconcat (che-telemetry-query prof filters root))))))
      ("self.inspect"
       (let ((sc (intern (or (che-types-alist-get params 'scope) "assembly"))))
         (che-self-inspect kernel self-reg sc
                           (list :target (che-types-alist-get params 'target)
                                 :offset (or (che-types-alist-get params 'offset) 0)
                                 :limit (or (che-types-alist-get params 'limit) 50)))))
      ("self.operate"
       (let ((res (che-self-operate
                   kernel self-reg
                   (list :name (che-types-alist-get params 'action)
                         :target (che-types-alist-get params 'target)
                         :params (che-types-alist-get params 'params)
                         :reason (or (che-types-alist-get params 'reason) "daemon RPC")
                         :actor '(:kind human :id "daemon-rpc" :generation 0)))))
         `((ok . ,(if (plist-get res :ok) t :false))
           (result_state . ,(symbol-name (or (plist-get res :result-state) 'unknown)))
           (output . ,(or (plist-get res :output) :null))
           (error . ,(or (plist-get res :error) :null)))))
      ("schedule.add"
       (che-kernel-call kernel 'scheduler 'add params))
      ("schedule.list"
       `((jobs . ,(vconcat (che-kernel-call kernel 'scheduler 'list)))))
      ("schedule.remove"
       (che-kernel-call kernel 'scheduler 'remove (che-types-alist-get params 'id)))
      ("schedule.pause"
       (che-kernel-call kernel 'scheduler 'pause (che-types-alist-get params 'id)))
      ("schedule.resume"
       (che-kernel-call kernel 'scheduler 'resume (che-types-alist-get params 'id)))
      ("schedule.preview"
       `((slots . ,(vconcat
                    (che-kernel-call
                     kernel 'scheduler 'preview
                     params
                     (che-types-alist-get params 'from)
                     (or (che-types-alist-get params 'count) 5))))))
      ("bot.status"
       (che-kernel-call kernel 'bot 'status))
      ("bot.channel.send"
       (che-kernel-call kernel 'channel 'send
                        (or (che-types-alist-get params 'group_id) "default")
                        (or (che-types-alist-get params 'text) "")))
      ("run.start"
       (let* ((ikey (che-types-alist-get params 'idempotency_key))
              (icache (plist-get runtime :idempotency-cache))
              (ckey (and (stringp ikey) (not (string-empty-p ikey)) (cons "run.start" ikey)))
              (cached (and ckey icache (gethash ckey icache))))
         (if cached
             cached
            (let* ((cfg (plist-get runtime :config))
                   (sid (che-types-alist-get params 'session_id))
                   (sdir (and sid (expand-file-name
                                   sid (che-config-profile-subdir prof "sessions" root))))
                   (sess (cond
                          ((and sid (plist-get runtime :session-runs)
                                (gethash sid (plist-get runtime :session-runs)))
                           (error "Session is busy, use run.queue or run.steer"))
                          ((and sdir (file-directory-p sdir)) (che-session-open sdir root))
                          (sid (error "Session not found: %s" sid))
                          (t (che-session-create :profile prof :cwd cwd :root root))))
                   (runs-tbl (plist-get runtime :runs-table))
                   (sruns (plist-get runtime :session-runs))
                   (bcast (plist-get runtime :sse-broadcast))
                   (h (che-loop-run
                       (list :kernel kernel :self-registry self-reg
                             :session sess
                             :prompt (or (che-types-alist-get params 'prompt) "")
                             :provider (or (che-types-alist-get params 'provider)
                                           (and sess (che-session-provider sess))
                                           (che-types-alist-get cfg 'default_provider))
                             :model (or (che-types-alist-get params 'model)
                                        (and sess (che-session-model sess))
                                        (che-types-alist-get cfg 'default_model))
                             :base-url (or (che-types-alist-get params 'base_url)
                                           (che-types-alist-get cfg 'default_base_url))
                             :api-key (or (che-types-alist-get params 'api_key)
                                          (che-types-alist-get cfg 'default_api_key))
                             :profile prof :cwd (che-session-cwd sess)
                             :on-done (lambda (result)
                                        (che-base-daemon--retire runtime (che-session-id sess) result))
                             :on-event (lambda (ev)
                                         (when bcast
                                           (funcall bcast
                                                    (append (list :session-id (che-session-id sess))
                                                            ev)))))))
                  (rid (che-run-id (plist-get h :run)))
                  (res `((run_id . ,rid)
                         (session_id . ,(che-session-id sess))
                         (status . ,(symbol-name (funcall (plist-get h :status))))
                         (generation . ,(or (plist-get runtime :generation) "")))))
             (when (che-base-daemon--run-busy-p h)
               (when runs-tbl (puthash rid h runs-tbl))
               (when sruns (puthash (che-session-id sess) h sruns)))
             (when (and ckey icache) (che-base-daemon--remember icache ckey res))
             res))))
      ("run.steer"
       (let* ((ikey (che-types-alist-get params 'idempotency_key))
              (icache (plist-get runtime :idempotency-cache))
              (ckey (and (stringp ikey) (not (string-empty-p ikey)) (cons "run.steer" ikey)))
              (cached (and ckey icache (gethash ckey icache))))
         (if cached
             cached
           (let* ((h (che-base-daemon--resolve-run runtime params))
                  (txt (or (che-types-alist-get params 'text) ""))
                  (rid (and h (che-run-id (plist-get h :run)))))
             (if (null h)
                 (error "Unknown run_id or session_id")
               (funcall (plist-get h :steer) txt)
               (let ((res `((ok . t) (run_id . ,rid) (action . "steered"))))
                 (when (and ckey icache) (che-base-daemon--remember icache ckey res))
                 res))))))
      ("run.queue"
       (let* ((ikey (che-types-alist-get params 'idempotency_key))
              (icache (plist-get runtime :idempotency-cache))
              (ckey (and (stringp ikey) (not (string-empty-p ikey)) (cons "run.queue" ikey)))
              (cached (and ckey icache (gethash ckey icache))))
         (if cached
             cached
           (let* ((h (che-base-daemon--resolve-run runtime params))
                  (txt (or (che-types-alist-get params 'text) ""))
                  (rid (and h (che-run-id (plist-get h :run)))))
             (if (null h)
                 (error "Unknown run_id or session_id")
               (funcall (plist-get h :follow-up) txt)
               (let ((res `((ok . t) (run_id . ,rid) (action . "queued"))))
                 (when (and ckey icache) (che-base-daemon--remember icache ckey res))
                 res))))))
      ("run.cancel"
       (let* ((rid (che-types-alist-get params 'run_id))
              (h (and (plist-get runtime :runs-table)
                      (gethash rid (plist-get runtime :runs-table)))))
         (if (null h)
             (error "Unknown run_id: %s" rid)
           (funcall (plist-get h :abort))
           `((ok . t) (run_id . ,rid) (action . "cancelled")))))
      ("run.status"
       (let* ((rid (che-types-alist-get params 'run_id))
              (h (and (plist-get runtime :runs-table)
                      (gethash rid (plist-get runtime :runs-table))))
              (status (if h (funcall (plist-get h :status))
                        (and (stringp rid) (plist-get runtime :finished-runs)
                             (gethash rid (plist-get runtime :finished-runs))))))
         (unless status (error "Unknown run_id: %s" rid))
         `((run_id . ,rid) (status . ,(symbol-name status))
           (generation . ,(or (plist-get runtime :generation) "")))))
      (_
       (error "Unknown RPC method: %s" method)))))

(defun che-base-daemon-start (runtime &optional opts)
  "Start headless loopback daemon over RUNTIME.
OPTS keys: :host (default `127.0.0.1') :port (default 0) :token
:max-body-bytes :keepalive-sec :extra-http-handler.
Returns handle plist (:host :port :token :state-file :url :stop)."
  (let* ((prof (plist-get runtime :profile))
         (root (plist-get runtime :root-dir))
         (host (or (plist-get opts :host) "127.0.0.1"))
         (port (or (plist-get opts :port) 0))
         (token (or (plist-get opts :token) (che-host-random-hex 24)))
         (max-bytes (or (plist-get opts :max-body-bytes) che-daemon-max-body-bytes))
         (state-file (che-base-daemon--state-file prof root))
         (events-file (che-base-daemon--events-file prof root))
         (conns (make-hash-table :test 'eq))
         (runs-tbl (make-hash-table :test 'equal))
         (session-runs (make-hash-table :test 'equal))
         (idempotency-cache (make-hash-table :test 'equal))
         (generation (che-host-uuid "gen"))
         (ring-cap 1024)
         (loaded (che-base-daemon--load-events events-file ring-cap))
         (seq (car loaded))
         (event-ring (cdr loaded))
         (sse-clients nil)
         (keepalive-tmr nil)
         (broadcast-fn nil)
         (srv nil))
    (che-base-daemon--cleanup-stale-state state-file)
    (setq broadcast-fn
          (lambda (ev)
            (setq seq (1+ seq))
            (let ((frame (che-base-daemon--serialize-event seq generation ev)))
              (setq event-ring (cons (cons seq frame) event-ring))
              (when-let* ((end (nthcdr (1- ring-cap) event-ring))) (setcdr end nil))
              (ignore-errors
                (if (zerop (% seq ring-cap))
                    (che-base-daemon--checkpoint-events events-file event-ring)
                  (che-host-append-line
                   events-file
                   (che-host-json-encode `((seq . ,seq) (frame . ,frame))))))
              (dolist (c sse-clients)
                (ignore-errors (funcall (plist-get c :send) frame))))))
    (let ((rt (append (list :sse-broadcast broadcast-fn
                            :generation generation
                            :current-seq-fn (lambda () seq)
                            :finished-runs (make-hash-table :test 'equal)
                            :runs-table runs-tbl
                            :session-runs session-runs
                            :idempotency-cache idempotency-cache)
                      runtime)))
      (setq srv
            (che-host-tcp-listen
             host port
             (list
              :on-data
              (lambda (conn data)
                (let* ((proc (plist-get conn :proc))
                       (acc (concat (or (gethash proc conns) "") data))
                       (sep-crlf (string-search "\r\n\r\n" acc))
                       (sep-lf (string-search "\n\n" acc))
                       (sep (cond (sep-crlf (cons sep-crlf 4))
                                  (sep-lf (cons sep-lf 2)))))
                  (puthash proc acc conns)
                  (when sep
                    (let* ((hdr (substring acc 0 (car sep)))
                           (body (substring acc (+ (car sep) (cdr sep))))
                           (lines (split-string hdr "\r?\n"))
                           (req-line (or (car lines) ""))
                           (parts (split-string req-line " " t))
                           (method (or (nth 0 parts) ""))
                           (path (or (nth 1 parts) "/"))
                           (clen (let ((case-fold-search t))
                                   (if (string-match "Content-Length:[ \t]*\\([0-9]+\\)" hdr)
                                       (string-to-number (match-string 1 hdr))
                                     0)))
                           (auth (let ((case-fold-search t))
                                   (when (string-match "Authorization:[ \t]*Bearer[ \t]+\\([^ \r\n]+\\)" hdr)
                                     (match-string 1 hdr)))))
                      (cond
                       ((> clen max-bytes)
                        (remhash proc conns)
                        (che-base-daemon--send-http conn 413 "application/json"
                                                    "{\"error\":\"payload_too_large\"}"))
                       ((>= (string-bytes body) clen)
                        (remhash proc conns)
                        (let ((req-body (if (> clen 0)
                                            (decode-coding-string
                                             (substring (encode-coding-string body 'utf-8) 0 clen)
                                             'utf-8)
                                          "")))
                        (cond
                         ((and (string-prefix-p "/hooks/" path)
                               (plist-get opts :extra-http-handler)
                               (funcall (plist-get opts :extra-http-handler)
                                        conn method path hdr req-body))
                          nil)
                         ((not (che-host-secure-equal-p auth token))
                          (che-base-daemon--send-http conn 401 "application/json"
                                                      "{\"error\":\"unauthorized\"}"))
                         ((and (string= method "GET")
                               (or (string= path "/events")
                                   (string-prefix-p "/events?" path)))
                          (funcall (plist-get conn :send)
                                   "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nCache-Control: no-cache\r\n\r\n: ok\n\n")
                          ;; Replay missed buffered frames when `after=<seq>' or `Last-Event-ID' provided
                          (when-let* ((after-seq (che-base-daemon--parse-after-seq path hdr)))
                            (dolist (pair (reverse event-ring))
                              (when (> (car pair) after-seq)
                                (ignore-errors (funcall (plist-get conn :send) (cdr pair))))))
                          (push conn sse-clients))
                         ((and (string= method "POST") (string= path "/rpc"))
                          (condition-case err
                              (let* ((req (che-host-json-decode req-body))
                                     (id (che-types-alist-get req 'id))
                                     (rpc-m (che-types-alist-get req 'method))
                                     (rpc-p (che-types-alist-get req 'params))
                                     (hdr-gen (let ((case-fold-search t))
                                                (when (string-match "X-Che-Generation:[ \t]*\\([^ \r\n]+\\)" hdr)
                                                  (match-string 1 hdr))))
                                     (exp-gen (or hdr-gen
                                                  (che-types-alist-get req 'expected_generation)
                                                  (and (listp rpc-p)
                                                       (che-types-alist-get rpc-p 'expected_generation)))))
                                (if (and (member rpc-m che-daemon-mutating-rpcs)
                                         (stringp exp-gen)
                                         (not (string-empty-p exp-gen))
                                         (not (string= exp-gen generation)))
                                    (che-base-daemon--send-http
                                     conn 409 "application/json"
                                     (che-host-json-encode
                                      `((error . ((code . 409)
                                                  (message . "stale_generation")
                                                  (current_generation . ,generation))))))
                                  (let ((res (che-base-daemon--dispatch-rpc rt rpc-m rpc-p)))
                                    (che-base-daemon--send-http
                                     conn 200 "application/json"
                                     (che-host-json-encode `((jsonrpc . "2.0") (id . ,id) (result . ,res)))))))
                            (error
                             (che-base-daemon--send-http
                              conn 400 "application/json"
                              (che-host-json-encode `((error . ((message . ,(error-message-string err))))))))))
                         ((when-let* ((eh (plist-get opts :extra-http-handler)))
                            (funcall eh conn method path hdr req-body)))
                         (t
                          (che-base-daemon--send-http conn 404 "application/json"
                                                      "{\"error\":\"not_found\"}"))))))))))
              :on-close
              (lambda (conn _reason)
                (remhash (plist-get conn :proc) conns)
                (setq sse-clients (delq conn sse-clients)))))))
    (let* ((actual-port (plist-get srv :port))
           (base-url (format "http://%s:%d" host actual-port))
           (ka-sec (or (plist-get opts :keepalive-sec) 15)))
      (che-host-write-file
       state-file
       (che-host-json-encode `((host . ,host) (port . ,actual-port)
                               (url . ,base-url)
                               (cwd . ,(or (plist-get runtime :cwd) ""))
                               (pid . ,(che-base-daemon--pid)) (token . ,token)
                               (generation . ,generation)
                               (profile . ,prof)))
       #o600)
      (che-host-set-file-modes state-file #o600)
      (setq keepalive-tmr
            (che-host-timer-repeat
             ka-sec (lambda ()
                      (dolist (c sse-clients)
                        (ignore-errors (funcall (plist-get c :send) ": keepalive\n\n"))))))
      (list :host host :port actual-port :token token :url base-url
            :generation generation
            :broadcast broadcast-fn
            :state-file state-file
            :stop (lambda ()
                    (when keepalive-tmr
                      (che-host-timer-cancel keepalive-tmr)
                      (setq keepalive-tmr nil))
                    (let (active)
                      (maphash (lambda (_id handle) (push handle active)) runs-tbl)
                      (dolist (handle active) (funcall (plist-get handle :abort))))
                    (dolist (c sse-clients)
                      (ignore-errors (funcall (plist-get c :close))))
                    (setq sse-clients nil)
                    (funcall (plist-get srv :close))
                    (ignore-errors (delete-file state-file)))))))

(defun che-base-daemon-make-proxy-binding (port base-url token &optional rpc-map-fn healthy-fn)
  "Create a cancellable proxy binding to BASE-URL for PORT.
Dispatch takes OP, a completion callback, and optional PARAMS.  Unknown
outcomes are never retried.  RPC-MAP-FN maps OP and HEALTHY-FN probes health."
  (che-kernel-make-proxy-binding
   port 'daemon-rpc
   (lambda (op callback &optional params)
     (let ((pending t) handle deadline chunks)
       (cl-labels
           ((finish (value &optional cancel)
              (when pending
                (setq pending nil)
                (when deadline (che-host-timer-cancel deadline))
                (when (and cancel handle)
                  (ignore-errors (funcall (plist-get handle :cancel))))
                (che-host-timer-after 0 callback value)))
            (unknown (reason)
              (finish (list :outcome 'unknown :reason reason) t)))
         (setq deadline (che-host-timer-after 6 #'unknown "timeout"))
         (condition-case err
             (let* ((method (if rpc-map-fn (funcall rpc-map-fn op) (format "%s.%s" port op)))
                    (payload (che-host-json-encode
                              `((jsonrpc . "2.0") (id . ,(che-host-uuid "rpc"))
                                (method . ,method) (params . ,(or params (che-host-empty-object)))))))
               (setq handle
                     (che-host-http-stream
                      (list :url (concat (string-trim-right base-url "/") "/rpc")
                            :method "POST"
                            :headers (list '("Content-Type" . "application/json")
                                           (cons "Authorization" (concat "Bearer " token)))
                            :body payload :first-byte-timeout 5 :idle-timeout 5)
                      nil
                      (lambda (chunk) (when pending (push chunk chunks)))
                      (lambda ()
                        (when pending
                          (let ((out (ignore-errors
                                       (che-host-json-decode (apply #'concat (nreverse chunks))))))
                            (if out (finish (or (che-types-alist-get out 'result) out))
                              (unknown "invalid_response")))))
                      (lambda (e) (unknown (or (plist-get e :message) "disconnect"))))))
           (error (unknown (error-message-string err))))
         (list :cancel (lambda () (unknown "cancelled"))))))
   nil healthy-fn))

(defun che-base-daemon--parse-cli-flags (args)
  "Parse simple daemon CLI ARGS into plist (:cmd :profile :root :port :host)."
  (let ((cmd "start")
        (profile "default")
        (root nil)
        (port 0)
        (host "127.0.0.1")
        (rest args))
    (when (and rest (member (car rest) '("start" "status" "stop")))
      (setq cmd (pop rest)))
    (while rest
      (let ((cur (pop rest)))
        (cond
         ((string= cur "--profile") (when rest (setq profile (pop rest))))
         ((string= cur "--root") (when rest (setq root (pop rest))))
         ((string= cur "--host") (when rest (setq host (pop rest))))
         ((string= cur "--port") (when rest (setq port (string-to-number (pop rest))))))))
    (list :cmd cmd :profile profile :root root :port port :host host)))

(defun che-base-daemon-cli-main (&optional args)
  "CLI entrypoint for `che daemon start|status|stop'."
  (let* ((parsed (che-base-daemon--parse-cli-flags args))
         (cmd (plist-get parsed :cmd))
         (prof (plist-get parsed :profile))
         (root (plist-get parsed :root))
         (state-file (che-base-daemon--state-file prof root)))
    (pcase cmd
      ("status"
       (if (not (file-regular-p state-file))
           (progn (princ (che-host-json-encode '((running . :false)))) (princ "\n") 1)
         (let* ((raw (che-host-read-file state-file 65536))
                (obj (ignore-errors (che-host-json-decode raw)))
                (pid (and (listp obj) (che-types-alist-get obj 'pid)))
                (alive-p (if (fboundp 'signal-process)
                             (and (integerp pid) (che-base-daemon--process-alive-p pid))
                           t)))
           (if (not alive-p)
               (progn
                 (princ (concat (che-host-json-encode
                                 `((running . :false)
                                   (stale . t)
                                   (pid . ,(or pid :null))
                                   (profile . ,(or (che-types-alist-get obj 'profile) prof))))
                                "\n"))
                 1)
             (princ (concat (che-host-json-encode
                             `((running . t)
                               (host . ,(che-types-alist-get obj 'host))
                               (port . ,(che-types-alist-get obj 'port))
                               (pid . ,pid)
                               (profile . ,(or (che-types-alist-get obj 'profile) prof))))
                            "\n"))
             0))))
      ("stop"
       (if (not (file-regular-p state-file))
           (progn (princ "Daemon not running.\n") 0)
         (let* ((raw (ignore-errors (che-host-read-file state-file 65536)))
                (obj (and raw (ignore-errors (che-host-json-decode raw))))
                (pid (and (listp obj) (che-types-alist-get obj 'pid))))
           (when (and (integerp pid) (> pid 0) (fboundp 'signal-process))
             (ignore-errors (signal-process pid 'SIGTERM)))
           (ignore-errors (delete-file state-file))
           (princ "Daemon stopped.\n")
           0)))
      ("start"
       (let* ((create-fn (intern "che-assembly-daemon-create"))
              (rt (when (fboundp create-fn)
                    (funcall create-fn (list :profile prof :root-dir root :cwd default-directory))))
              (handle (if (and rt (plist-get rt :start-daemon))
                          (funcall (plist-get rt :start-daemon)
                                   (list :host (plist-get parsed :host)
                                         :port (plist-get parsed :port)))
                        (che-base-daemon-start
                         (list :profile prof :root-dir root :cwd default-directory)
                         (list :host (plist-get parsed :host)
                               :port (plist-get parsed :port))))))
         (princ (concat (che-host-json-encode
                         `((status . "listening")
                           (url . ,(plist-get handle :url))
                           (port . ,(plist-get handle :port))
                           (state_file . ,(plist-get handle :state-file))
                           (profile . ,prof)))
                        "\n"))
         (unwind-protect
             (while (file-regular-p (plist-get handle :state-file))
               (che-host-drain-events 0.1))
           (funcall (plist-get handle :stop)))
         0))
      (_
       (princ "Usage: che daemon start|status|stop [--profile P] [--root DIR] [--port N]\n")
       2))))

(provide 'che-base-daemon)
;;; che-base-daemon.el ends here
