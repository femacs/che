;;; che-memory.el --- 3-layer profile-isolated memory with Secret Guard and FTS5 -*- lexical-binding: t; -*-

;;; Commentary:
;; Implements 3-layer memory strictly scoped per profile:
;;   - `ephemeral': decaying entries in `memory/ephemeral.jsonl'
;;   - `notes': durable Markdown files in `memory/notes/<id>.md'
;;   - `knowledge': read-only curated files in `knowledge/*.md'
;; Rejects writes containing secrets via Secret Guard, builds rebuildable async
;; FTS5 indexes, and supplies Epoch boundary snapshots so mid-turn saves never
;; alter the frozen prompt prefix.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'che-host)
(require 'che-types)
(require 'che-config)
(require 'che-kernel)
(require 'che-memory-fts)

(defconst che-memory-default-decay-lambda 0.15
  "Default exponential daily decay constant lambda.")

(defconst che-memory-default-prune-threshold 0.1
  "Default minimum decayed score below which ephemeral entries prune.")

(defun che-memory--secret-patterns ()
  "Return regular expressions matching sensitive tokens for Secret Guard."
  (list
   (concat "\\b" "sk" "-[A-Za-z0-9_-]\\{6,\\}")
   (concat "\\b" "ghp" "_[A-Za-z0-9]\\{8,\\}")
   (concat "\\b" "AKIA" "[0-9A-Z]\\{8,\\}")
   "\\bBearer [A-Za-z0-9._-]\\{8,\\}"
   "-----BEGIN [A-Z ]*PRIVATE KEY-----"))

(defun che-memory-contains-secret-p (text)
  "Return non-nil if TEXT matches any Secret Guard pattern."
  (let ((s (or text ""))
        (hit nil))
    (dolist (pat (che-memory--secret-patterns))
      (when (and (not hit) (string-match-p pat s))
        (setq hit pat)))
    hit))

(defun che-memory-decay-score (importance age-days &optional decay-lambda)
  "Compute exponentially decayed score IMPORTANCE * exp(-LAMBDA * AGE-DAYS)."
  (let ((imp (float (or importance 1.0)))
        (age (max 0.0 (float (or age-days 0.0))))
        (lam (float (or decay-lambda che-memory-default-decay-lambda))))
    (* imp (exp (- (* lam age))))))

(defun che-memory--ephemeral-path (profile &optional root)
  "Return path to ephemeral JSONL store for PROFILE under ROOT."
  (expand-file-name "ephemeral.jsonl"
                    (che-config-profile-subdir profile "memory" root)))

(defun che-memory--notes-dir (profile &optional root)
  "Return durable notes directory for PROFILE under ROOT."
  (che-config-profile-subdir profile "memory/notes" root))

(defun che-memory--knowledge-dir (profile &optional root)
  "Return read-only knowledge directory for PROFILE under ROOT."
  (che-config-profile-subdir profile "knowledge" root))

(defun che-memory--normalize-layer (layer)
  "Normalize LAYER symbol or string to `ephemeral', `notes', or `knowledge'."
  (let ((s (downcase (if (symbolp layer) (symbol-name layer) (or layer "notes")))))
    (cond
     ((member s '("ephemeral" "short" "working")) 'ephemeral)
     ((member s '("knowledge" "kb" "readonly")) 'knowledge)
     ((member s '("notes" "note" "durable")) 'notes)
     (t (error "Unknown memory layer: %s" layer)))))

(defun che-memory--read-ephemeral (profile &optional root)
  "Load all ephemeral memory alists for PROFILE under ROOT."
  (let ((f (che-memory--ephemeral-path profile root))
        (out nil))
    (when (file-regular-p f)
      (dolist (ln (split-string (che-host-read-file f) "\n" t))
        (let ((trimmed (string-trim ln)))
          (unless (string-empty-p trimmed)
            (when-let* ((obj (ignore-errors (che-host-json-decode trimmed))))
              (when (listp obj)
                (push obj out)))))))
    (nreverse out)))

(defun che-memory--write-ephemeral (profile rows &optional root)
  "Atomically write ephemeral ROWS back to PROFILE store."
  (che-config-ensure-profile profile root)
  (let ((f (che-memory--ephemeral-path profile root))
        (txt (mapconcat #'che-host-json-encode rows "\n")))
    (che-host-write-file f (if (string-empty-p txt) "" (concat txt "\n")))))

(defun che-memory--list-md-layer (dir layer-name)
  "Scan Markdown documents under DIR tagging each alist with LAYER-NAME."
  (if (not (file-directory-p dir))
      nil
    (let ((files (sort (directory-files dir t "\\.md\\'") #'string<))
          (out nil))
      (dolist (f files)
        (when (file-regular-p f)
          (let* ((id (file-name-base f))
                 (content (che-host-read-file f)))
            (push `((id . ,id)
                    (layer . ,layer-name)
                    (path . ,f)
                    (tags_text . "")
                    (text . ,content))
                  out))))
      (nreverse out))))

(defun che-memory-list (profile &optional layer root)
  "List memory entries for PROFILE, optionally filtered to LAYER."
  (let ((target (and layer (che-memory--normalize-layer layer)))
        (docs nil))
    (when (or (null target) (eq target 'ephemeral))
      (dolist (e (che-memory--read-ephemeral profile root))
        (push e docs)))
    (when (or (null target) (eq target 'notes))
      (setq docs (append (nreverse (che-memory--list-md-layer
                                    (che-memory--notes-dir profile root) "notes"))
                         docs)))
    (when (or (null target) (eq target 'knowledge))
      (setq docs (append (nreverse (che-memory--list-md-layer
                                    (che-memory--knowledge-dir profile root) "knowledge"))
                         docs)))
    docs))

(defun che-memory-rebuild-index (profile &optional root done-fn)
  "Collect all 3 layers for PROFILE and rebuild async FTS5 index."
  (let ((docs (che-memory-list profile nil root)))
    (che-memory-fts-rebuild-async profile docs root done-fn)))

(defun che-memory-save (profile layer text &optional opts done-fn)
  "Save TEXT into PROFILE memory LAYER respecting Secret Guard and RO rules.
OPTS keys: :root :id :tags :importance :decay-lambda :created-at-ms."
  (let* ((p (che-config-validate-profile profile))
         (root (plist-get opts :root))
         (norm (che-memory--normalize-layer layer))
         (body (or text "")))
    (cond
     ((eq norm 'knowledge)
      (let ((res (list :ok nil :error "knowledge layer is read-only")))
        (when done-fn (funcall done-fn res))
        res))
     ((che-memory-contains-secret-p body)
      (let ((res (list :ok nil :error "Secret Guard blocked sensitive credential write")))
        (when done-fn (funcall done-fn res))
        res))
     (t
      (che-config-ensure-profile p root)
      (let* ((id (or (plist-get opts :id) (che-host-uuid "mem")))
             (tags (or (plist-get opts :tags) nil))
             (tags-txt (if (stringp tags) tags (mapconcat #'identity tags " "))))
        (if (eq norm 'notes)
            (let ((path (expand-file-name (concat id ".md")
                                          (che-memory--notes-dir p root))))
              (che-host-write-file path body))
          (let* ((imp (or (plist-get opts :importance) 1.0))
                 (lam (or (plist-get opts :decay-lambda) che-memory-default-decay-lambda))
                 (ts (or (plist-get opts :created-at-ms) (che-host-now-ms)))
                 (row `((id . ,id)
                        (layer . "ephemeral")
                        (text . ,body)
                        (tags_text . ,tags-txt)
                        (importance . ,imp)
                        (decay_lambda . ,lam)
                        (created_at_ms . ,ts)))
                 (cur (che-memory--read-ephemeral p root))
                 (filtered (cl-remove-if (lambda (r) (equal (alist-get 'id r) id)) cur)))
            (che-memory--write-ephemeral p (append filtered (list row)) root)))
        (let ((res (list :ok t :id id :layer norm :profile p)))
          (che-memory-rebuild-index
           p root
           (lambda (_idx-res)
             (when done-fn (funcall done-fn res))))
          res))))))

(defun che-memory-delete (profile id &optional root done-fn)
  "Delete note or ephemeral memory entry ID from PROFILE."
  (let* ((p (che-config-validate-profile profile))
         (note-path (expand-file-name (concat id ".md") (che-memory--notes-dir p root)))
         (deleted nil))
    (when (file-regular-p note-path)
      (delete-file note-path)
      (setq deleted t))
    (let* ((cur (che-memory--read-ephemeral p root))
           (next (cl-remove-if (lambda (r) (equal (alist-get 'id r) id)) cur)))
      (when (< (length next) (length cur))
        (che-memory--write-ephemeral p next root)
        (setq deleted t)))
    (che-memory-rebuild-index
     p root
     (lambda (_r)
       (when done-fn (funcall done-fn (list :ok deleted :id id)))))
    (list :ok deleted :id id)))

(defun che-memory-decay (profile &optional root threshold now-ms done-fn)
  "Prune expired ephemeral memories below THRESHOLD score for PROFILE."
  (let* ((p (che-config-validate-profile profile))
         (thresh (or threshold che-memory-default-prune-threshold))
         (now (or now-ms (che-host-now-ms)))
         (cur (che-memory--read-ephemeral p root))
         (kept nil)
         (pruned 0))
    (dolist (e cur)
      (let* ((imp (or (alist-get 'importance e) 1.0))
             (lam (or (alist-get 'decay_lambda e) che-memory-default-decay-lambda))
             (cts (or (alist-get 'created_at_ms e) now))
             (age-days (/ (max 0.0 (float (- now cts))) 86400000.0))
             (score (che-memory-decay-score imp age-days lam)))
        (if (>= score thresh)
            (push e kept)
          (setq pruned (1+ pruned)))))
    (che-memory--write-ephemeral p (nreverse kept) root)
    (che-memory-rebuild-index
     p root
     (lambda (_r)
       (when done-fn
         (funcall done-fn (list :ok t :kept (length kept) :pruned pruned)))))
    (list :ok t :kept (length kept) :pruned pruned)))

(defun che-memory-search (profile query &optional opts done-fn)
  "Search PROFILE memory across all 3 layers; auto-rebuilds deleted FTS5 DB."
  (let* ((p (che-config-validate-profile profile))
         (root (plist-get opts :root))
         (limit (or (plist-get opts :limit) 20))
         (docs (che-memory-list p nil root))
         (db (che-memory-fts-db-path p root)))
    (if (and docs (not (file-regular-p db)))
        (che-memory-fts-rebuild-async
         p docs root
         (lambda (_r)
           (che-memory-fts-search-async p docs query root limit done-fn)))
      (che-memory-fts-search-async p docs query root limit done-fn))))

(defun che-memory-snapshot (profile &optional root max-items now-ms)
  "Capture an immutable formatted Epoch boundary memory snapshot for PROFILE."
  (let* ((p (che-config-validate-profile profile))
         (cap (max 1 (or max-items 12)))
         (now (or now-ms (che-host-now-ms)))
         (lines nil))
    (dolist (doc (che-memory-list p nil root))
      (when (< (length lines) cap)
        (let ((layer (alist-get 'layer doc))
              (id (alist-get 'id doc))
              (txt (or (alist-get 'text doc) "")))
          (if (equal layer "ephemeral")
              (let* ((imp (or (alist-get 'importance doc) 1.0))
                     (lam (or (alist-get 'decay_lambda doc) che-memory-default-decay-lambda))
                     (cts (or (alist-get 'created_at_ms doc) now))
                     (age (/ (max 0.0 (float (- now cts))) 86400000.0))
                     (score (che-memory-decay-score imp age lam)))
                (when (>= score che-memory-default-prune-threshold)
                  (push (format "- [ephemeral:%s] %s" id txt) lines)))
            (push (format "- [%s:%s] %s" layer id txt) lines)))))
    (mapconcat #'identity (nreverse lines) "\n")))

(defun che-memory-register (ctx profile &optional root)
  "Register profile-isolated `memory' service on kernel context CTX."
  (let ((prof (che-config-validate-profile profile)))
    (che-kernel-register
     ctx
     (list :name 'memory
           :purpose "Store and retrieve profile memory."
           :provides '(memory)
           :requires '(config)
           :activate
           (lambda (_f)
             (list
              (cons 'memory
                    (lambda (op &rest args)
                      (pcase op
                        ('save (apply #'che-memory-save prof args))
                        ('search (apply #'che-memory-search prof args))
                        ('list (apply #'che-memory-list prof args))
                        ('delete (apply #'che-memory-delete prof args))
                        ('decay (apply #'che-memory-decay prof args))
                        ('rebuild (che-memory-rebuild-index prof root (car args)))
                        ('snapshot (che-memory-snapshot prof root (car args)))
                        (_ (error "Unknown memory op: %S" op)))))))))))

(provide 'che-memory)
;;; che-memory.el ends here
