;;; che-host-common.el --- Dual-host async/IO primitives for Emacs & Eliscript -*- lexical-binding: t; -*-

;;; Commentary:
;; Isolates all host I/O, JSON fidelity, UTF-8 file operations, async HTTP/SSE,
;; async process execution, timers, TCP loopback sockets, clipboard, and TTY
;; helpers behind a single contract shared by GNU Emacs 31/32 and Eliscript.
;;
;; Only `che-host-drain-events' inside this file is permitted to call
;; `accept-process-output' with a bounded timeout for top-level CLI/test loops.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'url)

(declare-function gnutls-negotiate "gnutls")

(defvar url-request-method)
(defvar url-request-extra-headers)
(defvar url-request-data)
(defvar url-http-end-of-headers)
(defvar url-http-response-status)

(defconst che-host--eliscript-p
  (and (or (boundp 'eliscript-version)
           (fboundp 'el-url-retrieve)
           (equal (getenv "ELISCRIPT_COMMAND_NAME") "eliscript"))
       t)
  "Non-nil when running under the Eliscript runtime.")

(defvar che-host--uuid-counter 0
  "Monotonic sequence counter for `che-host-uuid'.")

(defun che-host-kind ()
  "Return host runtime identifier: `eliscript' or `emacs'."
  (if che-host--eliscript-p 'eliscript 'emacs))

(defun che-host-now-ms ()
  "Return monotonic/wall clock time in integer milliseconds."
  (truncate (* (float-time) 1000.0)))

(defun che-host-iso8601 (&optional time)
  "Return UTC ISO-8601 timestamp string for TIME (defaults to now)."
  (format-time-string "%Y-%m-%dT%H:%M:%SZ" time t))

(defun che-host-random-hex (&optional nbytes)
  "Return NBYTES (default 16) bytes encoded as lowercase hexadecimal.
Uses `/dev/urandom' when available and falls back to PRNG if unreadable."
  (let* ((count (max 1 (or nbytes 16)))
         (raw-bytes
          (when (and (not che-host--eliscript-p)
                     (file-readable-p "/dev/urandom"))
            (condition-case nil
                (with-temp-buffer
                  (when (fboundp 'set-buffer-multibyte)
                    (set-buffer-multibyte nil))
                  (insert-file-contents-literally "/dev/urandom" nil 0 count)
                  (let ((s (buffer-string)))
                    (when (= (length s) count)
                      s)))
              (error nil))))
         (out nil))
    (if raw-bytes
        (dotimes (i count)
          (push (format "%02x" (aref raw-bytes i)) out))
      (dotimes (_ count)
        (push (format "%02x" (random 256)) out)))
    (apply #'concat (nreverse out))))

(defun che-host-secure-equal-p (a b)
  "Compare strings A and B in constant time over UTF-8 bytes."
  (when (and (stringp a) (stringp b))
    (let* ((ba (encode-coding-string a 'utf-8))
           (bb (encode-coding-string b 'utf-8))
           (la (length ba))
           (lb (length bb))
           (diff (logxor la lb))
           (n (max la lb)))
      (dotimes (i n)
        (let ((ca (if (< i la) (aref ba i) 0))
              (cb (if (< i lb) (aref bb i) 0)))
          (setq diff (logior diff (logxor ca cb)))))
      (= diff 0))))

(defun che-host-uuid (&optional prefix)
  "Return a unique identifier string, optionally prefixed with PREFIX."
  (setq che-host--uuid-counter (1+ che-host--uuid-counter))
  (format "%s-%x-%x-%s"
          (or prefix "id")
          (che-host-now-ms)
          che-host--uuid-counter
          (che-host-random-hex 4)))

(defun che-host-sha256 (text)
  "Return lowercase 64-char SHA-256 hex digest of UTF-8 encoded TEXT."
  (let ((bytes (encode-coding-string (or text "") 'utf-8)))
    (secure-hash 'sha256 bytes)))

(defun che-host--hex-to-bytes (hex)
  "Convert lowercase HEX string into a list of byte integers 0..255."
  (let ((len (/ (length hex) 2))
        (out nil)
        (i 0))
    (while (< i len)
      (push (string-to-number (substring hex (* 2 i) (+ (* 2 i) 2)) 16) out)
      (setq i (1+ i)))
    (nreverse out)))

(defun che-host-hmac-sha256 (key message)
  "Return lowercase 64-char RFC 2104 HMAC-SHA256 hex for UTF-8 KEY and MESSAGE."
  (let* ((k-str (encode-coding-string (or key "") 'utf-8))
         (m-str (encode-coding-string (or message "") 'utf-8))
         (k-bytes (string-to-list k-str))
         (m-bytes (string-to-list m-str)))
    (when (> (length k-bytes) 64)
      (setq k-bytes (che-host--hex-to-bytes
                     (secure-hash 'sha256 (apply #'unibyte-string k-bytes)))))
    (while (< (length k-bytes) 64)
      (setq k-bytes (append k-bytes '(0))))
    (let* ((ipad (apply #'unibyte-string (mapcar (lambda (b) (logxor b #x36)) k-bytes)))
           (opad (apply #'unibyte-string (mapcar (lambda (b) (logxor b #x5c)) k-bytes)))
           (inner-in (concat ipad (apply #'unibyte-string m-bytes)))
           (inner-bytes (che-host--hex-to-bytes (secure-hash 'sha256 inner-in)))
           (outer-in (concat opad (apply #'unibyte-string inner-bytes))))
      (secure-hash 'sha256 outer-in))))

(defun che-host-empty-object ()
  "Return an empty JSON object representation that serializes as `{}`."
  (make-hash-table :test 'equal))

(defun che-host--json-alist-p (val)
  "Return non-nil if VAL is a proper alist suitable for `json-serialize'."
  (and (consp val)
       (let ((ok t)
             (cur val))
         (while (and ok (consp cur))
           (let ((pair (car cur)))
             (if (and (consp pair)
                      (or (and (symbolp (car pair))
                               (not (memq (car pair) '(nil t :null :false))))
                          (stringp (car pair))))
                 (setq cur (cdr cur))
               (setq ok nil))))
         (and ok (null cur)))))

(defun che-host--normalize-json-for-encode (val)
  "Normalize non-alist lists to vectors and unibyte UTF-8 strings to multibyte."
  (cond
   ((and (stringp val) (not che-host--eliscript-p)
         (fboundp 'multibyte-string-p) (not (multibyte-string-p val)))
    (decode-coding-string val 'utf-8))
   ((hash-table-p val)
    (let ((ht (make-hash-table :test (hash-table-test val))))
      (maphash (lambda (k v)
                 (puthash k (che-host--normalize-json-for-encode v) ht))
               val)
      ht))
   ((vectorp val)
    (vconcat (mapcar #'che-host--normalize-json-for-encode (append val nil))))
   ((che-host--json-alist-p val)
    (mapcar (lambda (pair)
              (cons (car pair) (che-host--normalize-json-for-encode (cdr pair))))
            val))
   ((listp val)
    (if (null val)
        nil
      (vconcat (mapcar #'che-host--normalize-json-for-encode val))))
   (t val)))

(defun che-host-json-encode (value)
  "Encode VALUE to multibyte UTF-8 JSON (objects, false, null, vectors)."
  (let ((raw (json-serialize (che-host--normalize-json-for-encode value))))
    (if (or che-host--eliscript-p
            (and (fboundp 'multibyte-string-p) (not (multibyte-string-p raw))))
        (decode-coding-string raw 'utf-8)
      raw)))

(defun che-host--normalize-json-decoded (val)
  "Recursively normalize vectors into lists when host returns vectors."
  (cond
   ((vectorp val)
    (mapcar #'che-host--normalize-json-decoded (append val nil)))
   ((consp val)
    (cons (che-host--normalize-json-decoded (car val))
          (che-host--normalize-json-decoded (cdr val))))
   (t val)))

(defun che-host-json-decode (json-str)
  "Decode JSON-STR cleanly into alist/list/`:null'/`:false'."
  (let ((res (json-parse-string (or json-str "")
                                :object-type 'alist
                                :array-type 'list
                                :null-object :null
                                :false-object :false)))
    (if che-host--eliscript-p
        (che-host--normalize-json-decoded res)
      res)))

(defun che-host-ensure-parent-dir (path)
  "Create parent directory of PATH if missing."
  (let ((dir (file-name-directory (expand-file-name path))))
    (when (and dir (not (file-directory-p dir)))
      (make-directory dir t))))

(defun che-host-read-file (path &optional max-bytes)
  "Read UTF-8 file at PATH. Signals an error if size exceeds MAX-BYTES."
  (let* ((abs (expand-file-name path))
         (attrs (and (file-exists-p abs) (file-attributes abs)))
         (size (and attrs (nth 7 attrs))))
    (when (and max-bytes size (> size max-bytes))
      (error "File exceeds max-bytes (%d > %d): %s" size max-bytes abs))
    (let ((coding-system-for-read 'utf-8-unix))
      (with-temp-buffer
        (insert-file-contents abs)
        (buffer-string)))))

(defun che-host-write-file (path content &optional mode)
  "Atomically write UTF-8 CONTENT to PATH via temp file and rename.
When optional integer MODE is provided (e.g. #o600), sets file modes on the
temporary file before writing payload bytes to avoid a permission window."
  (let* ((abs (expand-file-name path))
         (dir (file-name-directory abs))
         (tmp (expand-file-name
               (format ".%s.tmp.%s"
                       (file-name-nondirectory abs)
                       (che-host-random-hex 4))
               dir)))
    (che-host-ensure-parent-dir abs)
    (let ((coding-system-for-write 'utf-8-unix))
      (if (integerp mode)
          (let ((prev-modes (when (fboundp 'default-file-modes)
                              (default-file-modes))))
            (unwind-protect
                (progn
                  (when (fboundp 'set-default-file-modes)
                    (set-default-file-modes mode))
                  (with-temp-buffer
                    (write-region (point-min) (point-max) tmp nil 'silent))
                  (ignore-errors (set-file-modes tmp mode))
                  (with-temp-buffer
                    (insert (or content ""))
                    (write-region (point-min) (point-max) tmp nil 'silent)))
              (when (and prev-modes (fboundp 'set-default-file-modes))
                (set-default-file-modes prev-modes))))
        (with-temp-buffer
          (insert (or content ""))
          (write-region (point-min) (point-max) tmp nil 'silent))))
    (rename-file tmp abs t)
    t))

(defun che-host-append-line (path line)
  "Append one UTF-8 LINE (adding trailing newline) to PATH safely."
  (let* ((abs (expand-file-name path))
         (clean (replace-regexp-in-string "[\r\n]+\\'" "" (or line "")))
         (payload (concat clean "\n"))
         (coding-system-for-write 'utf-8-unix))
    (che-host-ensure-parent-dir abs)
    (with-temp-buffer
      (insert payload)
      (write-region (point-min) (point-max) abs t 'silent))
    t))

(defun che-host-set-file-modes (path mode)
  "Set octal file permissions MODE (e.g. #o600) on PATH."
  (set-file-modes (expand-file-name path) mode))

(defun che-host-timer-after (seconds fn &rest args)
  "Invoke FN with ARGS once after SECONDS asynchronously. Return handle."
  (run-at-time (max 0.001 (float seconds)) nil
               (lambda (f a) (apply f a))
               fn args))

(defun che-host-timer-repeat (seconds fn &rest args)
  "Invoke FN with ARGS every SECONDS asynchronously. Return handle."
  (let ((sec (max 0.01 (float seconds))))
    (run-at-time sec sec (lambda (f a) (apply f a)) fn args)))

(defun che-host-timer-cancel (timer)
  "Cancel TIMER handle safely."
  (when timer
    (ignore-errors (cancel-timer timer)))
  nil)

(defun che-host-drain-events (&optional max-sec)
  "Pump asynchronous I/O and due timers for up to MAX-SEC (default 0.02)."
  (accept-process-output nil (or max-sec 0.02)))

(defun che-host-executable-find (program)
  "Return full path to executable PROGRAM, or nil if absent."
  (executable-find program))

;; ------------------------------------------------------------------
;; Async Child Process
;; ------------------------------------------------------------------

(defun che-host--spawn-kill-tree (proc)
  "Best-effort terminate PROC and any descendants."
  (when (and proc (process-live-p proc))
    (let ((pid (ignore-errors (process-id proc))))
      (when (and (integerp pid) (> pid 0))
        (if (che-host-executable-find "pkill")
            (let ((process-connection-type nil))
              (ignore-errors
                (make-process
                 :name "che-kill-tree"
                 :connection-type 'pipe
                 :command (list "pkill" "-TERM" "-P" (number-to-string pid))
                 :noquery t
                 :sentinel #'ignore)))
          (when (fboundp 'signal-process)
            (ignore-errors (signal-process pid 'SIGTERM))))))
    (ignore-errors (delete-process proc))))

(cl-defun che-host-spawn (spec on-stdout on-stderr on-exit)
  "Spawn async child process defined by plist SPEC.
SPEC keys: :argv :cwd :env :max-output-bytes.
Callbacks: ON-STDOUT (chunk), ON-STDERR (chunk), ON-EXIT (code signal).
Returns plist (:pid n :live-p fn :send fn :eof fn :kill fn :process proc)."
  (let* ((argv (plist-get spec :argv))
         (cwd (or (plist-get spec :cwd) default-directory))
         (env (plist-get spec :env))
         (coding (or (plist-get spec :coding) 'utf-8-unix))
         (max-bytes (or (plist-get spec :max-output-bytes) (* 4 1024 1024)))
         (default-directory (file-name-as-directory (expand-file-name cwd)))
         (process-environment (if env (append env process-environment) process-environment))
         (cancelled nil)
         (exited nil)
         (out-bytes 0)
         (truncated nil)
         (stderr-proc nil)
         (err-buf nil)
         (main-proc nil))
    (unless (and (listp argv) (consp argv))
      (error "che-host-spawn requires non-empty :argv list"))
    (unless (file-directory-p default-directory)
      (when on-stderr
        (funcall on-stderr (format "Directory does not exist: %s\n" default-directory)))
      (when on-exit
        (funcall on-exit 1 nil))
      (cl-return-from che-host-spawn
        (list :pid nil :live-p (lambda () nil)
              :send #'ignore :eof #'ignore :kill #'ignore :process nil)))
    (setq err-buf (generate-new-buffer " *che-proc-err*"))
    (when (fboundp 'make-pipe-process)
      (setq stderr-proc
            (ignore-errors
              (make-pipe-process
               :name "che-spawn-stderr"
               :buffer err-buf
               :noquery t
               :coding 'utf-8-unix
               :filter (lambda (_p chunk)
                         (when (and (not cancelled) (not truncated) on-stderr
                                    (stringp chunk) (> (length chunk) 0))
                           (setq out-bytes (+ out-bytes (string-bytes chunk)))
                           (if (> out-bytes max-bytes)
                               (progn
                                 (setq truncated t)
                                 (che-host--spawn-kill-tree main-proc))
                             (funcall on-stderr chunk))))))))
    (setq main-proc
          (let ((process-connection-type nil))
            (make-process
             :name (file-name-nondirectory (car argv))
             :connection-type 'pipe
             :command argv
             :buffer nil
             :stderr (or stderr-proc err-buf)
             :noquery t
             :coding coding
             :filter (lambda (_p chunk)
                       (when (and (not cancelled) (not truncated) on-stdout
                                  (stringp chunk) (> (length chunk) 0))
                         (setq out-bytes (+ out-bytes (string-bytes chunk)))
                         (if (> out-bytes max-bytes)
                             (progn
                               (setq truncated t)
                               (che-host--spawn-kill-tree main-proc))
                           (funcall on-stdout chunk))))
             :sentinel (lambda (p event)
                         (when (and (not exited) (not (process-live-p p)))
                           (setq exited t)
                           (when (and (null stderr-proc) (buffer-live-p err-buf) on-stderr (not cancelled))
                             (let ((err-txt (with-current-buffer err-buf (buffer-string))))
                               (when (> (length err-txt) 0)
                                 (funcall on-stderr err-txt))))
                           (when (and stderr-proc (process-live-p stderr-proc))
                             (ignore-errors (delete-process stderr-proc)))
                           (when (buffer-live-p err-buf)
                             (ignore-errors (kill-buffer err-buf)))
                           (let* ((status (process-status p))
                                  (code (if (fboundp 'process-exit-status) (process-exit-status p) 0))
                                  (sig (cond (cancelled 'cancelled)
                                             (truncated 'output-limit)
                                             ((eq status 'signal) event)
                                             (t nil))))
                             (when (and on-exit (not cancelled))
                               (funcall on-exit code sig))
                             (when (and on-exit cancelled)
                               (funcall on-exit (or code 130) 'cancelled))))))))
    (list :pid (and main-proc (ignore-errors (process-id main-proc)))
          :process main-proc
          :live-p (lambda () (and main-proc (process-live-p main-proc)))
          :truncated-p (lambda () truncated)
          :send (lambda (text)
                  (when (and main-proc (process-live-p main-proc) (stringp text))
                    (condition-case nil
                        (progn
                          (process-send-string main-proc (encode-coding-string text 'utf-8))
                          t)
                      (error nil))))
          :eof (lambda ()
                 (when (and main-proc (process-live-p main-proc))
                   (ignore-errors (process-send-eof main-proc))))
          :kill (lambda ()
                  (setq cancelled t)
                  (che-host--spawn-kill-tree main-proc)
                  (when (and stderr-proc (process-live-p stderr-proc))
                    (ignore-errors (delete-process stderr-proc)))))))

;; ------------------------------------------------------------------
;; Async HTTP / SSE Streaming
;; ------------------------------------------------------------------

(defun che-host--parse-raw-headers (header-text)
  "Parse raw HTTP HEADER-TEXT into (status . alist)."
  (let ((lines (split-string (or header-text "") "\r?\n" t))
        (status 200)
        (alist nil))
    (when lines
      (when (string-match "HTTP/[0-9.]+[ \t]+\\([0-9]+\\)" (car lines))
        (setq status (string-to-number (match-string 1 (car lines)))))
      (dolist (line (cdr lines))
        (when (string-match "\\`\\([^:]+\\):[ \t]*\\(.*\\)\\'" line)
          (push (cons (downcase (string-trim (match-string 1 line)))
                      (string-trim (match-string 2 line)))
                alist))))
    (cons status (nreverse alist))))

(defun che-host--parse-http-url (url)
  "Parse HTTP(S) URL string into plist (:https-p :host :port :host-hdr :path)."
  (unless (and (stringp url)
               (string-match "\\`\\(https?\\)://\\([^/:]+\\)\\(?::\\([0-9]+\\)\\)?\\(.*\\)\\'" url))
    (error "Invalid HTTP URL: %s" url))
  (let* ((scheme (downcase (match-string 1 url)))
         (host (match-string 2 url))
         (port-str (match-string 3 url))
         (rest (match-string 4 url))
         (https-p (string= scheme "https"))
         (port (if port-str (string-to-number port-str) (if https-p 443 80)))
         (host-hdr (if port-str (format "%s:%s" host port-str) host))
         (path (cond ((string-empty-p rest) "/")
                     ((string-prefix-p "?" rest) (concat "/" rest))
                     (t rest))))
    (list :https-p https-p :host host :port port :host-hdr host-hdr :path path)))

(defun che-host--utf8-split-complete (bytes &optional flush-p)
  "Decode complete UTF-8 chars from unibyte BYTES, returning (STR . CARRY)."
  (let ((len (length bytes)))
    (if (or flush-p (= len 0))
        (cons (decode-coding-string bytes 'utf-8) "")
      (let ((cut len)
            (i (1- len))
            (limit (max 0 (- len 4))))
        (while (and (>= i limit) (= cut len))
          (let ((b (aref bytes i)))
            (cond
             ((< b #x80) (setq i -1))
             ((>= b #xc0)
              (let ((need (cond ((>= b #xf0) 4)
                                ((>= b #xe0) 3)
                                (t 2))))
                (when (< (- len i) need)
                  (setq cut i)))
              (setq i -1))
             (t (setq i (1- i))))))
        (cons (if (> cut 0) (decode-coding-string (substring bytes 0 cut) 'utf-8) "")
              (if (< cut len) (substring bytes cut) ""))))))

(defun che-host--same-origin-p (url-a url-b)
  "Return non-nil if URL-A and URL-B share scheme, host, and port."
  (condition-case nil
      (let ((pa (che-host--parse-http-url url-a))
            (pb (che-host--parse-http-url url-b)))
        (and (eq (plist-get pa :https-p) (plist-get pb :https-p))
             (string= (downcase (plist-get pa :host))
                      (downcase (plist-get pb :host)))
             (= (plist-get pa :port) (plist-get pb :port))))
    (error nil)))

(defun che-host--strip-auth-headers (headers)
  "Remove credential-bearing headers from HEADERS alist."
  (cl-remove-if
   (lambda (h)
     (member (downcase (format "%s" (car h)))
             '("authorization" "x-api-key" "cookie" "proxy-authorization")))
   headers))

(defun che-host--no-proxy-p (host)
  "Return non-nil when HOST matches `NO_PROXY' / `no_proxy' exclusions."
  (let ((raw (or (getenv "NO_PROXY") (getenv "no_proxy") ""))
        (low-host (downcase (or host "")))
        (skip nil))
    (when (not (string-empty-p (string-trim raw)))
      (dolist (entry (split-string raw "," t "[ \t\r\n]+"))
        (let ((pat (downcase (string-trim entry))))
          (cond
           ((string= pat "*") (setq skip t))
           ((string= pat low-host) (setq skip t))
           ((string-prefix-p "." pat)
            (when (or (string-suffix-p pat low-host)
                      (string= low-host (substring pat 1)))
              (setq skip t)))
           ((string-suffix-p (concat "." pat) low-host)
            (setq skip t))))))
    skip))

(defun che-host--resolve-proxy (parsed-url)
  "Resolve HTTP/HTTPS proxy spec for PARSED-URL, or nil if bypassed."
  (let ((https-p (plist-get parsed-url :https-p))
        (host (plist-get parsed-url :host)))
    (unless (che-host--no-proxy-p host)
      (let ((raw (if https-p
                     (or (getenv "HTTPS_PROXY") (getenv "https_proxy")
                         (getenv "HTTP_PROXY") (getenv "http_proxy"))
                   (or (getenv "HTTP_PROXY") (getenv "http_proxy")))))
        (when (and (stringp raw) (not (string-empty-p (string-trim raw))))
          (condition-case nil
              (let* ((trimmed (string-trim raw))
                     (auth-hdr nil)
                     (clean-url trimmed))
                (when (string-match "\\`\\(https?://\\)\\([^/@]+\\)@\\(.+\\)\\'" trimmed)
                  (let ((creds (match-string 2 trimmed)))
                    (setq auth-hdr
                          (cons "Proxy-Authorization"
                                (concat "Basic "
                                        (base64-encode-string
                                         (encode-coding-string creds 'utf-8) t)))
                          clean-url (concat (match-string 1 trimmed)
                                            (match-string 3 trimmed)))))
                (let ((p (che-host--parse-http-url clean-url)))
                  (list :host (plist-get p :host)
                        :port (plist-get p :port)
                        :https-p (plist-get p :https-p)
                        :auth-header auth-hdr)))
            (error nil)))))))

(defun che-host--http-stream-native (spec on-headers on-chunk on-end on-error &optional redirects)
  "Emacs native async HTTP/1.1 + TLS + chunked streamer for SPEC.
Strips sensitive headers on cross-origin redirects and supports HTTP/HTTPS
proxy routing via `HTTP_PROXY', `HTTPS_PROXY', and `NO_PROXY'."
  (let* ((url (plist-get spec :url))
         (parsed-url (che-host--parse-http-url url))
         (https-p (plist-get parsed-url :https-p))
         (host (plist-get parsed-url :host))
         (port (plist-get parsed-url :port))
         (host-hdr (plist-get parsed-url :host-hdr))
         (path (plist-get parsed-url :path))
         (proxy (che-host--resolve-proxy parsed-url))
         (proxy-http-p (and proxy (not https-p)))
         (proxy-connect-p (and proxy https-p))
         (connect-host (if proxy (plist-get proxy :host) host))
         (connect-port (if proxy (plist-get proxy :port) port))
         (req-target (if proxy-http-p url path))
         (method (or (plist-get spec :method) "GET"))
         (raw-headers (plist-get spec :headers))
         (raw-body (plist-get spec :body))
         (body-bytes (when raw-body
                       (if (multibyte-string-p raw-body)
                           (encode-coding-string raw-body 'utf-8)
                         raw-body)))
         (first-timeout (or (plist-get spec :first-byte-timeout) 45.0))
         (idle-timeout (or (plist-get spec :idle-timeout) 30.0))
         (redir-count (or redirects 0))
         (has-hdr (lambda (name)
                    (cl-some (lambda (h) (string= (downcase (format "%s" (car h))) name))
                             raw-headers)))
         (hdr-lines (list (format "%s %s HTTP/1.1" method req-target)))
         (done nil)
         (cancelled nil)
         (sent nil)
         (tunnel-ready (not proxy-connect-p))
         (tunnel-buf "")
         (headers-sent nil)
         (chunked-p nil)
         (skip-crlf nil)
         (content-len nil)
         (body-seen 0)
         (raw-acc "")
         (chunk-buf "")
         (utf8-carry "")
         (timer nil)
         (proc nil)
         (sub-cancel nil))
    (unless (funcall has-hdr "host")
      (push (format "Host: %s" host-hdr) hdr-lines))
    (unless (funcall has-hdr "accept-encoding")
      (push "Accept-Encoding: identity" hdr-lines))
    (unless (funcall has-hdr "connection")
      (push "Connection: close" hdr-lines))
    (when (and proxy-http-p (plist-get proxy :auth-header)
               (not (funcall has-hdr "proxy-authorization")))
      (let ((ah (plist-get proxy :auth-header)))
        (push (format "%s: %s" (car ah) (cdr ah)) hdr-lines)))
    (when (and body-bytes (not (funcall has-hdr "content-length")))
      (push (format "Content-Length: %d" (length body-bytes)) hdr-lines))
    (dolist (h raw-headers)
      (push (concat (encode-coding-string (format "%s" (car h)) 'utf-8)
                    ": "
                    (encode-coding-string (format "%s" (cdr h)) 'utf-8))
            hdr-lines))
    (let* ((req-bytes (concat (encode-coding-string
                               (concat (mapconcat #'identity (nreverse hdr-lines) "\r\n")
                                       "\r\n\r\n")
                               'utf-8)
                              (or body-bytes "")))
           (connect-bytes
            (when proxy-connect-p
              (let ((ch (list (format "CONNECT %s:%d HTTP/1.1" host port)
                              (format "Host: %s:%d" host port))))
                (when-let* ((ah (plist-get proxy :auth-header)))
                  (setq ch (append ch (list (format "%s: %s" (car ah) (cdr ah))))))
                (encode-coding-string
                 (concat (mapconcat #'identity ch "\r\n") "\r\n\r\n")
                 'utf-8)))))
      (cl-labels
          ((cleanup ()
             (when timer
               (che-host-timer-cancel timer)
               (setq timer nil))
             (when (and proc (process-live-p proc))
               (ignore-errors (delete-process proc)))
             (setq proc nil))
           (arm-timeout (secs kind)
             (when timer (che-host-timer-cancel timer))
             (setq timer
                   (che-host-timer-after
                    secs
                    (lambda ()
                      (unless (or done cancelled)
                        (setq done t)
                        (cleanup)
                        (when on-error
                          (funcall on-error (list :type kind :message (format "HTTP %s timeout (%ss)" kind secs)))))))))
           (emit-decoded (bytes &optional flush-p)
             (let* ((combined (concat utf8-carry bytes))
                    (split (che-host--utf8-split-complete combined flush-p))
                    (txt (car split)))
               (setq utf8-carry (cdr split))
               (when (and on-chunk (> (length txt) 0))
                 (funcall on-chunk txt))))
           (finish-ok ()
             (unless (or done cancelled)
               (setq done t)
               (emit-decoded "" t)
               (cleanup)
               (when on-end (funcall on-end))))
           (drain-chunked ()
             (let ((keep-going t))
               (while (and keep-going (not done) (not cancelled))
                 (when skip-crlf
                   (cond
                    ((string-prefix-p "\r\n" chunk-buf)
                     (setq chunk-buf (substring chunk-buf 2) skip-crlf nil))
                    ((string-prefix-p "\n" chunk-buf)
                     (setq chunk-buf (substring chunk-buf 1) skip-crlf nil))
                    ((>= (length chunk-buf) 2)
                     (setq skip-crlf nil))
                    (t (setq keep-going nil))))
                 (when (and keep-going (not skip-crlf))
                   (let ((eol (string-search "\r\n" chunk-buf))
                         (eol-len 2))
                     (unless eol
                       (setq eol (string-search "\n" chunk-buf)
                             eol-len 1))
                     (if (null eol)
                         (setq keep-going nil)
                       (let* ((sz-line (substring chunk-buf 0 eol))
                              (semi (string-search ";" sz-line))
                              (hex (string-trim (if semi (substring sz-line 0 semi) sz-line)))
                              (sz (string-to-number hex 16))
                              (data-start (+ eol eol-len)))
                         (cond
                          ((= sz 0)
                           (setq chunk-buf "" keep-going nil)
                           (finish-ok))
                          ((>= (- (length chunk-buf) data-start) sz)
                           (let ((piece (substring chunk-buf data-start (+ data-start sz))))
                             (setq chunk-buf (substring chunk-buf (+ data-start sz))
                                   skip-crlf t
                                   body-seen (+ body-seen (length piece)))
                             (emit-decoded piece)))
                          (t (setq keep-going nil))))))))))
           (handle-bytes (chunk)
             (unless (or done cancelled)
               (arm-timeout idle-timeout 'idle)
               (if (not tunnel-ready)
                   (progn
                     (setq tunnel-buf (concat tunnel-buf chunk))
                     (let ((sep (string-search "\r\n\r\n" tunnel-buf))
                           (sep-len 4))
                       (unless sep
                         (setq sep (string-search "\n\n" tunnel-buf)
                               sep-len 2))
                       (when sep
                         (let* ((raw-hdr (decode-coding-string (substring tunnel-buf 0 sep) 'utf-8))
                                (leftover (substring tunnel-buf (+ sep sep-len)))
                                (st (car (che-host--parse-raw-headers raw-hdr))))
                           (setq tunnel-buf "")
                           (if (not (and (>= st 200) (< st 300)))
                               (progn
                                 (setq done t)
                                 (cleanup)
                                 (when on-error
                                   (funcall on-error
                                            (list :type 'http-error :status st
                                                  :message (format "Proxy CONNECT failed: HTTP %s" st)))))
                             (condition-case terr
                                 (progn
                                   (require 'gnutls)
                                   (gnutls-negotiate :process proc :hostname host)
                                   (setq tunnel-ready t)
                                   (process-send-string proc req-bytes)
                                   (when (> (length leftover) 0)
                                     (handle-bytes leftover)))
                               (error
                                (setq done t)
                                (cleanup)
                                (when on-error
                                  (funcall on-error
                                           (list :type 'http-error :status nil
                                                 :message (format "Proxy TLS handshake failed: %s"
                                                                  (error-message-string terr))))))))))))
                 (if headers-sent
                     (cond
                      (chunked-p
                       (setq chunk-buf (concat chunk-buf chunk))
                       (drain-chunked))
                      (t
                       (setq body-seen (+ body-seen (length chunk)))
                       (emit-decoded chunk)
                       (when (and content-len (>= body-seen content-len))
                         (finish-ok))))
                   (setq raw-acc (concat raw-acc chunk))
                   (let ((sep (string-search "\r\n\r\n" raw-acc))
                         (sep-len 4))
                     (unless sep
                       (setq sep (string-search "\n\n" raw-acc)
                             sep-len 2))
                     (when sep
                       (let* ((raw-hdr (decode-coding-string (substring raw-acc 0 sep) 'utf-8))
                              (rest (substring raw-acc (+ sep sep-len)))
                              (parsed (che-host--parse-raw-headers raw-hdr))
                              (st (car parsed))
                              (hdrs (cdr parsed))
                              (loc (cdr (assoc "location" hdrs)))
                              (te (or (cdr (assoc "transfer-encoding" hdrs)) ""))
                              (cl (cdr (assoc "content-length" hdrs))))
                         (setq raw-acc "")
                         (if (and (memq st '(301 302 303 307 308)) loc (< redir-count 5))
                             (let* ((next-url (cond
                                               ((string-prefix-p "http" loc) loc)
                                               ((string-prefix-p "/" loc)
                                                (format "%s://%s%s" (if https-p "https" "http")
                                                        host-hdr loc))
                                               (t
                                                (format "%s://%s/%s" (if https-p "https" "http")
                                                        host-hdr loc))))
                                    (next-headers (if (che-host--same-origin-p url next-url)
                                                      raw-headers
                                                    (che-host--strip-auth-headers raw-headers)))
                                    (next-method (if (memq st '(301 302 303)) "GET" method))
                                    (next-body (if (memq st '(301 302 303)) nil raw-body)))
                               (setq done t)
                               (cleanup)
                               (setq sub-cancel
                                     (plist-get
                                      (che-host--http-stream-native
                                       (list :url next-url :method next-method
                                             :headers next-headers :body next-body
                                             :first-byte-timeout first-timeout
                                             :idle-timeout idle-timeout)
                                       on-headers on-chunk on-end on-error (1+ redir-count))
                                      :cancel)))
                           (setq headers-sent t
                                 chunked-p (and (string-search "chunked" (downcase te)) t)
                                 content-len (when (and cl (string-match-p "\\`[0-9]+\\'" (string-trim cl)))
                                               (string-to-number (string-trim cl))))
                           (when on-headers (funcall on-headers st hdrs))
                           (when (> (length rest) 0)
                             (if chunked-p
                                 (progn
                                   (setq chunk-buf (concat chunk-buf rest))
                                   (drain-chunked))
                               (setq body-seen (+ body-seen (length rest)))
                               (emit-decoded rest)
                               (when (and content-len (>= body-seen content-len))
                                 (finish-ok)))))))))))))
        (arm-timeout first-timeout 'first-byte)
        (condition-case err
            (progn
              (setq proc
                    (open-network-stream
                     "che-http" nil connect-host connect-port
                     :type (if (and https-p (not proxy-connect-p)) 'tls 'plain)
                     :nowait t
                     :coding 'binary))
              (set-process-query-on-exit-flag proc nil)
              (set-process-filter proc (lambda (_p ch) (handle-bytes ch)))
              (set-process-sentinel
               proc
               (lambda (p ev)
                 (unless (or done cancelled)
                   (cond
                    ((and (not sent) (eq (process-status p) 'open))
                     (setq sent t)
                     (condition-case serr
                         (process-send-string p (if proxy-connect-p connect-bytes req-bytes))
                       (error
                        (setq done t)
                        (cleanup)
                        (when on-error
                          (funcall on-error (list :type 'http-error :status nil
                                                  :message (error-message-string serr)))))))
                    ((not (process-live-p p))
                     (if headers-sent
                         (finish-ok)
                       (setq done t)
                       (cleanup)
                       (when on-error
                         (funcall on-error (list :type 'http-error :status nil
                                                 :message (format "HTTP connection closed: %s"
                                                                  (string-trim ev)))))))))))
              (when (and proc (not sent) (eq (process-status proc) 'open))
                (setq sent t)
                (process-send-string proc (if proxy-connect-p connect-bytes req-bytes))))
          (error
           (unless done
             (setq done t)
             (cleanup)
             (when on-error
               (funcall on-error (list :type 'http-error :status nil
                                       :message (error-message-string err)))))))
        (list :cancel
              (lambda ()
                (if sub-cancel
                    (funcall sub-cancel)
                  (unless (or done cancelled)
                    (setq cancelled t done t)
                    (cleanup)))))))))

(defun che-host-http-stream (spec on-headers on-chunk on-end on-error)
  "Execute async streaming HTTP request specified by SPEC.
SPEC keys: :url :method :headers :body :first-byte-timeout :idle-timeout.
Returns (:cancel fn)."
  (if (not che-host--eliscript-p)
      (che-host--http-stream-native spec on-headers on-chunk on-end on-error)
    (let* ((url (encode-coding-string (or (plist-get spec :url) "") 'utf-8))
           (method (encode-coding-string (or (plist-get spec :method) "GET") 'utf-8))
           (headers (mapcar (lambda (h)
                              (cons (encode-coding-string (format "%s" (car h)) 'utf-8)
                                    (encode-coding-string (format "%s" (cdr h)) 'utf-8)))
                            (plist-get spec :headers)))
           (body (plist-get spec :body))
           (first-timeout (or (plist-get spec :first-byte-timeout) 45.0))
           (idle-timeout (or (plist-get spec :idle-timeout) 30.0))
           (url-request-method method)
           (url-request-extra-headers headers)
           (url-request-data (when body (encode-coding-string body 'utf-8)))
           (done nil)
           (cancelled nil)
           (headers-sent nil)
           (timer nil)
           (req-buf nil))
      (cl-labels
          ((cleanup ()
             (when timer
               (che-host-timer-cancel timer)
               (setq timer nil))
             (when-let* ((proc (and req-buf (buffer-live-p req-buf) (get-buffer-process req-buf))))
               (ignore-errors (delete-process proc)))
             (when (and req-buf (buffer-live-p req-buf))
               (ignore-errors (kill-buffer req-buf))))
           (arm-timeout (secs kind)
             (when timer (che-host-timer-cancel timer))
             (setq timer
                   (che-host-timer-after
                    secs
                    (lambda ()
                      (unless (or done cancelled)
                        (setq done t)
                        (cleanup)
                        (when on-error
                          (funcall on-error (list :type kind :message (format "HTTP %s timeout (%ss)" kind secs)))))))))
           (emit-headers-if-ready (buf)
             (when (and (not headers-sent) (buffer-live-p buf))
               (with-current-buffer buf
                 (when (and (boundp 'url-http-end-of-headers) url-http-end-of-headers)
                   (let* ((hdr-end (min (point-max) url-http-end-of-headers))
                          (raw-hdr (buffer-substring-no-properties (point-min) hdr-end))
                          (parsed (che-host--parse-raw-headers raw-hdr))
                          (st (or (and (boundp 'url-http-response-status) url-http-response-status)
                                  (car parsed))))
                     (setq headers-sent t)
                     (when on-headers
                       (funcall on-headers st (cdr parsed))))))))
           (emit-new-body (buf raw-chunk)
             (when (and (not done) (not cancelled))
               (arm-timeout idle-timeout 'idle)
               (emit-headers-if-ready buf)
               (when (and raw-chunk (> (length raw-chunk) 0) on-chunk)
                 (funcall on-chunk (decode-coding-string raw-chunk 'utf-8))))))
        (arm-timeout first-timeout 'first-byte)
        (setq req-buf
              (url-retrieve
               url
               (lambda (status &rest _args)
                 (unless (or done cancelled)
                   (setq done t)
                   (emit-headers-if-ready (current-buffer))
                   (let* ((err (plist-get status :error))
                          (http-code
                           (or (and (boundp 'url-http-response-status)
                                    (integerp url-http-response-status)
                                    url-http-response-status)
                               (and (listp err) (integerp (car (last err))) (car (last err))))))
                     (cleanup)
                     (if err
                         (when on-error
                           (funcall on-error (list :type 'http-error
                                                   :status http-code
                                                   :detail err
                                                   :message (format "%S" err))))
                       (when on-end (funcall on-end))))))
               nil t t))
        (when (and req-buf (buffer-live-p req-buf))
          (when-let* ((proc (get-buffer-process req-buf)))
            (set-process-filter proc (lambda (_p chunk) (emit-new-body req-buf chunk)))))
        (list :cancel
              (lambda ()
                (unless (or done cancelled)
                  (setq cancelled t done t)
                  (cleanup))))))))

;; ------------------------------------------------------------------
;; Async TCP Loopback Sockets
;; ------------------------------------------------------------------

(defun che-host-tcp-listen (host port callbacks)
  "Listen asynchronously on HOST:PORT (PORT 0 picks ephemeral port).
CALLBACKS plist: :on-accept (client-handle) :on-data (client-handle data)
:on-close (client-handle reason).
Returns plist (:host h :port p :close fn)."
  (let ((conns (make-hash-table :test 'eq))
        (srv nil))
    (cl-labels
        ((wrap-conn (proc)
           (or (gethash proc conns)
               (let ((h (list :proc proc
                              :send (lambda (str)
                                      (when (and proc (process-live-p proc))
                                        (process-send-string proc (encode-coding-string str 'utf-8))))
                              :close (lambda ()
                                       (when proc
                                         (ignore-errors (delete-process proc)))))))
                 (puthash proc h conns)
                 h))))
      (setq srv
            (make-network-process
             :name "che-tcp-server"
             :server t
             :host (or host "127.0.0.1")
             :service (or port 0)
             :noquery t
             :coding 'utf-8-unix
             :filter (lambda (proc chunk)
                       (when-let* ((on-data (plist-get callbacks :on-data)))
                         (funcall on-data (wrap-conn proc) (decode-coding-string chunk 'utf-8))))
             :sentinel (lambda (proc event)
                         (cond
                          ((string-prefix-p "open from" event)
                           (when-let* ((on-accept (plist-get callbacks :on-accept)))
                             (funcall on-accept (wrap-conn proc))))
                          ((not (process-live-p proc))
                           (let ((h (gethash proc conns)))
                             (remhash proc conns)
                             (when (and h (plist-get callbacks :on-close))
                               (funcall (plist-get callbacks :on-close) h event))))))))
      (let ((contact (ignore-errors (process-contact srv t))))
        (list :host (or (plist-get contact :host) host "127.0.0.1")
              :port (or (plist-get contact :service) (cadr (ignore-errors (process-contact srv))) port)
              :process srv
              :close (lambda ()
                       (maphash (lambda (_k conn)
                                  (ignore-errors (funcall (plist-get conn :close))))
                                conns)
                       (clrhash conns)
                       (when srv (ignore-errors (delete-process srv)))))))))

(defun che-host-tcp-connect (host port callbacks)
  "Connect asynchronously to HOST:PORT.
CALLBACKS plist has :on-open, :on-data, and :on-close handlers.
Returns client handle (:send fn :close fn)."
  (let* ((handle (list :proc nil :send nil :close nil :opened nil))
         (proc nil))
    (setq proc
          (make-network-process
           :name "che-tcp-client"
           :host (or host "127.0.0.1")
           :service port
           :nowait t
           :noquery t
           :coding 'utf-8-unix
           :filter (lambda (_p chunk)
                     (when-let* ((on-data (plist-get callbacks :on-data)))
                       (funcall on-data handle (decode-coding-string chunk 'utf-8))))
           :sentinel (lambda (p event)
                       (unless (plist-get handle :proc)
                         (plist-put handle :proc p)
                         (plist-put handle :send
                                    (lambda (str)
                                      (when (and p (process-live-p p))
                                        (process-send-string p (encode-coding-string str 'utf-8)))))
                         (plist-put handle :close
                                    (lambda ()
                                      (when p (ignore-errors (delete-process p))))))
                       (cond
                        ((and (not (plist-get handle :opened)) (eq (process-status p) 'open))
                         (plist-put handle :opened t)
                         (when-let* ((on-open (plist-get callbacks :on-open)))
                           (funcall on-open handle)))
                        ((not (process-live-p p))
                         (when-let* ((on-close (plist-get callbacks :on-close)))
                           (funcall on-close handle event)))))))
    (unless (plist-get handle :proc)
      (plist-put handle :proc proc)
      (plist-put handle :send
                 (lambda (str)
                   (when (and proc (process-live-p proc))
                     (process-send-string proc (encode-coding-string str 'utf-8)))))
      (plist-put handle :close
                 (lambda ()
                   (when proc (ignore-errors (delete-process proc))))))
    (when (and (not (plist-get handle :opened)) (eq (process-status proc) 'open))
      (plist-put handle :opened t)
      (when-let* ((on-open (plist-get callbacks :on-open)))
        (funcall on-open handle)))
    handle))

;; ------------------------------------------------------------------
;; TTY & Async Clipboard (+ OSC 52)
;; ------------------------------------------------------------------

(defvar che-host--test-stdin-fn nil
  "Optional test override returning non-nil when simulating a TTY stdin.")

(defvar che-host--saved-stty nil
  "Saved `stty -g' state string restored on TUI exit.")

(defun che-host-stdin-tty-p ()
  "Return non-nil when standard input is connected to an interactive TTY."
  (cond
   (che-host--test-stdin-fn (funcall che-host--test-stdin-fn))
   ((equal (getenv "CHE_TTY_STDIN") "1") t)
   ((not noninteractive) t)
   (t
    ;; Probe fd 0 via shell `test -t 0' without blocking; cache only when false?
    ;; Avoid synchronous call-process — rely on fd probe only via async or env.
    nil)))

(defvar che-host--tty-cached-size nil
  "Cached `(COLS . ROWS)' pair last read asynchronously via `stty size'.")

(defun che-host-tty-size ()
  "Return (COLS . ROWS) for current terminal."
  (if (and (consp che-host--tty-cached-size)
           (> (car che-host--tty-cached-size) 0)
           (> (cdr che-host--tty-cached-size) 0))
      che-host--tty-cached-size
    (let ((cols (string-to-number (or (getenv "COLUMNS") "")))
          (rows (string-to-number (or (getenv "LINES") ""))))
      (cons (if (> cols 0) cols (if (fboundp 'frame-width) (frame-width) 80))
            (if (> rows 0) rows (if (fboundp 'frame-height) (frame-height) 24))))))

(defun che-host-tty-refresh-size (&optional on-done)
  "Asynchronously query live terminal size via `stty size' and update cache.
Calls optional ON-DONE with `(COLS . ROWS)' or nil."
  (if (or che-host--test-stdin-fn
          (not (che-host-executable-find "stty")))
      (when on-done (funcall on-done che-host--tty-cached-size))
    (let ((tty-dev (che-host--tty-device))
          (acc nil))
      (che-host-spawn
       (list :argv (list "sh" "-c" "trap '' TTOU; stty size < \"$1\"" "_" tty-dev))
       (lambda (ch) (push ch acc))
       nil
       (lambda (code _sig)
         (let* ((out (string-trim (apply #'concat (nreverse acc))))
                (sz (when (and (eql code 0)
                               (string-match "\\`\\([0-9]+\\)[ \t]+\\([0-9]+\\)\\'" out))
                      (let ((r (string-to-number (match-string 1 out)))
                            (c (string-to-number (match-string 2 out))))
                        (when (and (> c 0) (> r 0))
                          (cons c r))))))
           (when sz
             (setq che-host--tty-cached-size sz))
           (when on-done (funcall on-done sz))))))))

(defun che-host--tty-device ()
  "Return controlling TTY device path if known, or `/dev/tty'."
  (let ((dev (getenv "CHE_TTY_DEV")))
    (if (and (stringp dev) (not (string-empty-p dev)) (file-exists-p dev))
        dev
      "/dev/tty")))

(defun che-host-tty-write (text)
  "Write raw ANSI/UTF-8 TEXT unbuffered to TTY device or stdout."
  (let ((payload (or text ""))
        (dev (getenv "CHE_TTY_DEV")))
    (if (and (not che-host--eliscript-p)
             (stringp dev) (not (string-empty-p dev))
             (file-exists-p dev))
        (let ((coding-system-for-write 'raw-text)
              (bytes (encode-coding-string payload 'utf-8)))
          (write-region bytes nil dev t 'silent))
      (princ payload)))
  t)

(defun che-host-tty-set-raw (enabled-p &optional on-done)
  "Toggle raw no-echo terminal mode asynchronously via `stty'.
Saves previous stty state on enable and restores on disable.
Calls optional ON-DONE with non-nil on success."
  (if (or che-host--test-stdin-fn
          (not (che-host-executable-find "stty")))
      (when on-done (funcall on-done nil))
    (let* ((tty-dev (che-host--tty-device))
           (saved (bound-and-true-p che-host--saved-stty)))
      (if (not enabled-p)
          (progn
            (setq che-host--saved-stty nil)
            (che-host-spawn
             (list :argv (if (and (stringp saved) (not (string-empty-p saved)))
                             (list "sh" "-c" "trap '' TTOU; stty \"$2\" < \"$1\"" "_" tty-dev saved)
                           (list "sh" "-c" "trap '' TTOU; stty sane < \"$1\"" "_" tty-dev)))
             nil nil
             (lambda (code _sig) (when on-done (funcall on-done (eql code 0))))))
        (let ((acc nil))
          (che-host-spawn
           (list :argv (list "sh" "-c" "trap '' TTOU; stty -g < \"$1\"" "_" tty-dev))
           (lambda (ch) (push ch acc))
           nil
           (lambda (code _sig)
             (when (eql code 0)
               (setq che-host--saved-stty (string-trim (apply #'concat (nreverse acc)))))
             (che-host-spawn
              (list :argv (list "sh" "-c" "trap '' TTOU; stty -icanon -echo -isig min 1 time 0 < \"$1\"" "_" tty-dev))
              nil nil
              (lambda (c2 _s2) (when on-done (funcall on-done (eql c2 0))))))))))))

(defun che-host-tty-open-stdin (on-chunk &optional on-close)
  "Open non-blocking raw byte reader on standard input.
Calls ON-CHUNK with each UTF-8 decoded string chunk, and optional ON-CLOSE
on EOF.  Returns handle plist (:close fn :feed fn)."
  (let ((closed nil)
        (carry "")
        (proc-handle nil))
    (cl-labels
        ((emit (raw)
           (when (and (not closed) (stringp raw) (> (length raw) 0))
             (let* ((bytes (if (multibyte-string-p raw)
                               (encode-coding-string raw 'utf-8)
                             raw))
                    (combined (concat carry bytes))
                    (split (che-host--utf8-split-complete combined nil))
                    (txt (car split)))
               (setq carry (cdr split))
               (when (and on-chunk (> (length txt) 0))
                 (funcall on-chunk txt)))))
         (finish ()
           (unless closed
             (setq closed t)
             (when (> (length carry) 0)
               (let ((txt (car (che-host--utf8-split-complete carry t))))
                 (setq carry "")
                 (when (and on-chunk (> (length txt) 0))
                   (funcall on-chunk txt))))
             (when proc-handle
               (ignore-errors (funcall (plist-get proc-handle :kill))))
             (when on-close (funcall on-close)))))
      (if che-host--test-stdin-fn
          (list :close #'finish :feed #'emit)
        (let ((tty-dev (che-host--tty-device)))
          (when (and (equal (getenv "CHE_TTY_STDIN") "1")
                     (che-host-executable-find "cat"))
            (setq proc-handle
                  (che-host-spawn
                   (list :argv (list "sh" "-c" "exec cat < \"$1\"" "_" tty-dev)
                         :coding 'binary)
                   (lambda (chunk) (emit chunk))
                   nil
                   (lambda (_c _s) (finish))))))
        (list :close #'finish :feed #'emit
              :process (and proc-handle (plist-get proc-handle :process)))))))

(defun che-host-clipboard-write (text &optional on-done osc52-p)
  "Copy TEXT to system clipboard asynchronously and optionally emit OSC 52.
Calls ON-DONE with (:ok bool :method sym) when finished."
  (let* ((payload (or text ""))
         (cmd (cond
               ((che-host-executable-find "pbcopy") '("pbcopy"))
               ((che-host-executable-find "wl-copy") '("wl-copy"))
               ((che-host-executable-find "xclip") '("xclip" "-selection" "clipboard"))
               ((che-host-executable-find "xsel") '("xsel" "--clipboard" "--input"))
               (t nil))))
    (when (and (not che-host--eliscript-p) (fboundp 'kill-new))
      (ignore-errors (kill-new payload)))
    (when osc52-p
      (let ((b64 (base64-encode-string (encode-coding-string payload 'utf-8) t)))
        (che-host-tty-write (format "\033]52;c;%s\007" b64))))
    (if (null cmd)
        (when on-done
          (funcall on-done (list :ok (or osc52-p (not che-host--eliscript-p))
                                 :method (if osc52-p 'osc52 'kill-ring))))
      (let ((h (che-host-spawn
                (list :argv cmd)
                nil nil
                (lambda (code _sig)
                  (when on-done
                    (funcall on-done (list :ok (eql code 0) :method 'native)))))))
        (funcall (plist-get h :send) payload)
        (funcall (plist-get h :eof))))))

(provide 'che-host-common)
;;; che-host-common.el ends here
