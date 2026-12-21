;;; che-base-webhook.el --- Authenticated & deduplicated /hooks/<id> handler -*- lexical-binding: t; -*-

;;; Commentary:
;; Handles inbound HTTP webhooks (`/hooks/<id>') with HMAC-SHA256 signature
;; verification (`X-Che-Signature-256: sha256=<hex>') or Bearer token fallback,
;; and idempotent `delivery_id' deduplication persisted per profile.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'che-host)
(require 'che-types)
(require 'che-config)
(require 'che-telemetry)

(defconst che-base-webhook-max-dedup-bytes (* 2 1024 1024)
  "Rotate webhook delivery dedup log once it exceeds 2 MiB.")

(defun che-base-webhook--dedup-path (profile &optional root)
  "Return path to persistent webhook `delivery_id' dedup log for PROFILE."
  (expand-file-name "webhook-deliveries.jsonl"
                    (che-config-profile-subdir profile "bot" root)))

(defun che-base-webhook--rotate-if-needed (path)
  "Rotate dedup log PATH when its size exceeds `che-base-webhook-max-dedup-bytes'."
  (when (file-regular-p path)
    (let* ((attrs (file-attributes path))
           (size (and attrs (nth 7 attrs))))
      (when (and (integerp size) (>= size che-base-webhook-max-dedup-bytes))
        (ignore-errors (rename-file path (concat path ".1") t))))))

(defun che-base-webhook-seen-p (profile delivery-id &optional root)
  "Return non-nil if DELIVERY-ID was already processed under PROFILE."
  (let ((path (che-base-webhook--dedup-path profile root))
        (seen nil))
    (when (and delivery-id (not (string-empty-p delivery-id)) (file-regular-p path))
      (dolist (ln (split-string (che-host-read-file path) "\n" t))
        (when-let* ((obj (ignore-errors (che-host-json-decode (string-trim ln)))))
          (when (equal (che-types-alist-get obj 'delivery_id) delivery-id)
            (setq seen t)))))
    seen))

(defun che-base-webhook-record (profile hook-id delivery-id &optional root)
  "Persist processed DELIVERY-ID for HOOK-ID under PROFILE."
  (when (and delivery-id (not (string-empty-p delivery-id)))
    (che-config-ensure-profile profile root)
    (let ((path (che-base-webhook--dedup-path profile root)))
      (che-base-webhook--rotate-if-needed path)
      (che-host-append-line
       path
       (che-host-json-encode `((hook_id . ,hook-id)
                               (delivery_id . ,delivery-id)
                               (ts . ,(che-host-iso8601))))))))

(defun che-base-webhook-verify-hmac (secret body signature-header)
  "Return non-nil if SIGNATURE-HEADER matches HMAC-SHA256(SECRET, BODY)."
  (when (and (stringp secret) (not (string-empty-p secret))
             (stringp signature-header))
    (let* ((expected (concat "sha256=" (che-host-hmac-sha256 secret (or body ""))))
           (given (downcase (string-trim signature-header))))
      (che-host-secure-equal-p given expected))))

(defun che-base-webhook-verify-bearer (token auth-header)
  "Return non-nil if AUTH-HEADER matches Bearer TOKEN in constant time."
  (when (and (stringp token) (not (string-empty-p token))
             (stringp auth-header))
    (che-host-secure-equal-p (string-trim auth-header) token)))

(defun che-base-webhook-handle-http (opts conn method path hdr body)
  "Process `/hooks/<id>' request returning non-nil if handled.
OPTS keys: :profile :root-dir :hooks (hook-id -> plist with :secret,
:bearer-token, and :on-event)."
  (when (and (string= method "POST") (string-prefix-p "/hooks/" path))
    (let* ((clean-path (car (split-string path "?")))
           (hook-id (substring clean-path 7))
           (prof (or (plist-get opts :profile) "default"))
           (root (plist-get opts :root-dir))
           (hooks (plist-get opts :hooks))
           (cfg (cdr (assoc hook-id hooks)))
           (sig (let ((case-fold-search t))
                  (when (string-match "X-Che-Signature-256:[ \t]*\\([^ \r\n]+\\)" hdr)
                    (match-string 1 hdr))))
           (bearer (let ((case-fold-search t))
                     (when (string-match "Authorization:[ \t]*Bearer[ \t]+\\([^ \r\n]+\\)" hdr)
                       (match-string 1 hdr))))
           (did (let ((case-fold-search t))
                  (when (string-match "X-Che-Delivery-Id:[ \t]*\\([^ \r\n]+\\)" hdr)
                    (match-string 1 hdr))))
           (secret (and cfg (plist-get cfg :secret)))
           (btok (and cfg (plist-get cfg :bearer-token)))
           (auth-ok (cond
                     ((and (stringp secret) (not (string-empty-p secret))
                           (stringp sig) (not (string-empty-p sig)))
                      (che-base-webhook-verify-hmac secret body sig))
                     ((and (stringp btok) (not (string-empty-p btok)))
                      (che-base-webhook-verify-bearer btok bearer))
                     (t nil))))
      (cond
       ((null cfg)
        (che-base-webhook--send conn 404 "{\"error\":\"unknown_hook\"}") t)
       ((not auth-ok)
        (che-telemetry-log prof 'warn 'webhook "Invalid webhook credentials"
                           (list :hook hook-id))
        (che-base-webhook--send conn 401 "{\"error\":\"invalid_signature\"}") t)
       (t
        (let* ((obj (ignore-errors (che-host-json-decode body)))
               (effective-did (or did
                                  (and (listp obj) (che-types-alist-get obj 'delivery_id))
                                  (che-host-sha256 (or body "")))))
          (if (che-base-webhook-seen-p prof effective-did root)
              (che-base-webhook--send
               conn 200
               (che-host-json-encode `((ok . t) (duplicate . t) (delivery_id . ,effective-did))))
            (che-base-webhook-record prof hook-id effective-did root)
            (when-let* ((cb (plist-get cfg :on-event)))
              (funcall cb hook-id obj effective-did))
            (che-base-webhook--send
             conn 200
             (che-host-json-encode `((ok . t) (duplicate . :false) (delivery_id . ,effective-did))))))
        t)))))

(defun che-base-webhook--send (conn status json-body)
  "Send HTTP JSON response with STATUS over CONN."
  (let* ((reason (pcase status (200 "OK") (401 "Unauthorized") (404 "Not Found") (_ "Error")))
         (body (or json-body ""))
         (hdr (concat (format "HTTP/1.1 %d %s\r\n" status reason)
                      "Content-Type: application/json\r\n"
                      (format "Content-Length: %d\r\n" (string-bytes body))
                      "Connection: close\r\n\r\n")))
    (funcall (plist-get conn :send) (concat hdr body))
    (funcall (plist-get conn :close))))

(provide 'che-base-webhook)
;;; che-base-webhook.el ends here
