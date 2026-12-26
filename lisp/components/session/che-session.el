;;; che-session.el --- Append-only tree JSONL session store & recovery -*- lexical-binding: t; -*-

;;; Commentary:
;; Each session owns a single append-only `events.jsonl' file encoding a tree
;; via `id' and `parent_id'. Branching, forking, and rewinding never rewrite
;; committed bytes. Incomplete trailing JSON lines after a crash are quarantined
;; safely without data loss.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'che-host)
(require 'che-types)
(require 'che-config)

(defun che-session--entry-to-json-line (entry)
  "Serialize `che-session-entry' ENTRY into single-line JSON."
  (che-host-json-encode
   `((id . ,(che-session-entry-id entry))
     (parent_id . ,(or (che-session-entry-parent-id entry) :null))
     (ts . ,(che-session-entry-ts entry))
     (type . ,(symbol-name (che-session-entry-type entry)))
     (payload . ,(or (che-session-entry-payload entry) (che-host-empty-object))))))

(defun che-session--entry-from-alist (alist)
  "Decode ALIST into `che-session-entry'."
  (let ((pid (che-types-alist-get alist 'parent_id))
        (tp (che-types-alist-get alist 'type)))
    (che-session-entry-create
     :id (che-types-alist-get alist 'id)
     :parent-id (if (or (null pid) (eq pid :null)) nil pid)
     :ts (che-types-alist-get alist 'ts)
     :type (if (stringp tp) (intern tp) tp)
     :payload (che-types-alist-get alist 'payload))))

(defun che-session--events-path (session)
  "Return path to `events.jsonl' for SESSION."
  (expand-file-name "events.jsonl" (che-session-dir session)))

(defun che-session--index-path (profile &optional root)
  "Return path to `sessions.index.jsonl' for PROFILE."
  (expand-file-name "sessions.index.jsonl"
                    (che-config-profile-subdir profile "sessions" root)))

(defun che-session--update-index (session &optional root)
  "Append lightweight derived index record for SESSION."
  (let* ((idx-path (che-session--index-path (che-session-profile session) root))
         (row `((session_id . ,(che-session-id session))
                (profile . ,(che-session-profile session))
                (cwd . ,(or (che-session-cwd session) ""))
                (provider . ,(if (che-session-provider session)
                                 (symbol-name (che-session-provider session))
                               ""))
                (model . ,(or (che-session-model session) ""))
                (title . ,(or (che-session-title session) :null))
                (head_id . ,(or (che-session-head-id session) :null))
                (entry_count . ,(che-session-entry-count session))
                (updated_at . ,(che-host-iso8601)))))
    (che-host-append-line idx-path (che-host-json-encode row))))

(defun che-session--rebuild-active-branch (all-entries head-id)
  "Walk parent pointers from HEAD-ID in ALL-ENTRIES, oldest-first."
  (let ((branch nil)
        (seen (make-hash-table :test 'equal))
        (cur-id head-id))
    (while (and cur-id (not (gethash cur-id seen)))
      (puthash cur-id t seen)
      (if-let* ((entry (gethash cur-id all-entries)))
          (progn
            (push entry branch)
            (setq cur-id (che-session-entry-parent-id entry)))
        (setq cur-id nil)))
    branch))

(defun che-session--detect-pending-tools (entries)
  "Return trailing assistant tool_calls lacking matching tool_results."
  (let ((tail-assistant nil))
    (dolist (e entries)
      (pcase (che-session-entry-type e)
        ('assistant
         (let ((tc (che-types-alist-get (che-session-entry-payload e) 'tool_calls)))
           (setq tail-assistant (if (and (listp tc) (> (length tc) 0)) tc nil))))
        ('tool_result
         (let ((cid (che-types-alist-get (che-session-entry-payload e) 'call_id)))
           (setq tail-assistant
                 (cl-remove-if (lambda (c) (equal (che-types-alist-get c 'id) cid))
                               tail-assistant))))
        ('user (setq tail-assistant nil))
        ('compaction (setq tail-assistant nil))))
    tail-assistant))

(defun che-session-create (&rest opts)
  "Create and persist a new session from OPTS.
OPTS: :id :profile :cwd :project-root :provider :model :title
:approve-mode :root."
  (let* ((profile (or (plist-get opts :profile) "default"))
         (root (plist-get opts :root))
         (sid (or (plist-get opts :id) (che-host-uuid "s")))
         (sdir (expand-file-name
                sid (che-config-profile-subdir profile "sessions" root)))
         (cwd (expand-file-name (or (plist-get opts :cwd) default-directory)))
         (session (che-session-create-record
                   :id sid
                   :profile profile
                   :dir sdir
                   :cwd cwd
                   :project-root (plist-get opts :project-root)
                   :provider (plist-get opts :provider)
                   :model (plist-get opts :model)
                   :title (plist-get opts :title)
                   :approve-mode (or (plist-get opts :approve-mode) 'default)
                   :takeover-generation 0
                   :head-id nil
                   :entries nil
                   :all-entries (make-hash-table :test 'equal)
                   :usage-total (che-usage-create)
                   :runtime-meta (list :root root))))
    (make-directory sdir t)
    (che-session-append
     session 'meta
     `((session_id . ,sid)
       (profile . ,profile)
       (cwd . ,cwd)
       (project_root . ,(or (che-session-project-root session) :null))
       (provider . ,(if (che-session-provider session)
                        (symbol-name (che-session-provider session))
                      :null))
       (model . ,(or (che-session-model session) :null))
       (approve_mode . ,(symbol-name (che-session-approve-mode session)))
       (title . ,(or (che-session-title session) :null))))
    (che-session--update-index session root)
    session))

(defun che-session--branch-todos (entries)
  "Return the last explicit task list on the active branch ENTRIES."
  (let (items)
    (dolist (entry entries)
      (when (eq (che-session-entry-type entry) 'todos)
        (setq items (che-types-alist-get (che-session-entry-payload entry) 'items))))
    (append items nil)))

(defun che-session-append (session type payload &optional explicit-parent-id)
  "Append one immutable entry of TYPE with PAYLOAD onto SESSION in O(1)."
  (let* ((pid (or explicit-parent-id (che-session-head-id session)))
         (entry (che-session-entry-create
                 :id (che-host-uuid "e")
                 :parent-id (if (and (eq type 'meta) (null (che-session-head-id session))) nil pid)
                 :ts (che-host-iso8601)
                 :type type
                 :payload payload))
         (line (che-session--entry-to-json-line entry)))
    (che-host-append-line (che-session--events-path session) line)
    (puthash (che-session-entry-id entry) entry (che-session-all-entries session))
    (setf (che-session-head-id session) (che-session-entry-id entry))
    (if explicit-parent-id
        (let ((branch (che-session--rebuild-active-branch
                       (che-session-all-entries session) (che-session-entry-id entry))))
          (setf (che-session-entries session) branch
                (che-session-entry-tail session) (last branch)
                (che-session-entry-count session) (length branch)))
      (let ((cell (list entry)))
        (if-let* ((tail (che-session-entry-tail session)))
            (setcdr tail cell)
          (setf (che-session-entries session) cell))
        (setf (che-session-entry-tail session) cell)
        (cl-incf (che-session-entry-count session))))
    (cond
     (explicit-parent-id
      (setf (che-session-last-compaction session)
            (cl-find 'compaction (che-session-entries session)
                     :from-end t :key #'che-session-entry-type)
            (che-session-todos session) (che-session--branch-todos (che-session-entries session))))
     ((eq type 'compaction) (setf (che-session-last-compaction session) entry))
     ((eq type 'todos)
      (setf (che-session-todos session) (che-session--branch-todos (list entry)))))
    (when (eq type 'assistant)
      (when-let* ((u-alist (che-types-alist-get payload 'usage)))
        (che-types-usage-add (che-session-usage-total session)
                             (che-types-usage-from-alist u-alist))))
    (when (eq type 'run_summary)
      (setf (che-session-last-summary session) payload))
    (che-session--update-index session (plist-get (che-session-runtime-meta session) :root))
    entry))

(defun che-session-open (session-dir &optional root)
  "Open session at SESSION-DIR, repairing any truncated trailing line."
  (let* ((ev-path (expand-file-name "events.jsonl" session-dir))
         (raw (che-host-read-file ev-path))
         (lines (split-string raw "\n"))
         (valid-lines nil)
         (all-table (make-hash-table :test 'equal))
         (head-id nil)
         (title-override nil)
         (healed-warning nil)
         (meta-payload nil)
         (idx 0)
         (total (length lines)))
    (dolist (line lines)
      (setq idx (1+ idx))
      (let ((trimmed (string-trim line)))
        (unless (string-empty-p trimmed)
          (condition-case nil
              (let* ((obj (che-host-json-decode trimmed))
                     (entry (che-session--entry-from-alist obj)))
                (when (and (eq (che-session-entry-type entry) 'meta) (null meta-payload))
                  (setq meta-payload (che-session-entry-payload entry)))
                (when (and (eq (che-session-entry-type entry) 'label)
                           (equal (che-types-alist-get (che-session-entry-payload entry) 'kind) "head"))
                  (setq head-id (che-types-alist-get (che-session-entry-payload entry) 'target_id)))
                (when (and (eq (che-session-entry-type entry) 'label)
                           (equal (che-types-alist-get (che-session-entry-payload entry) 'kind) "title"))
                  (let ((nt (che-types-alist-get (che-session-entry-payload entry) 'title)))
                    (when (stringp nt) (setq title-override nt))))
                (puthash (che-session-entry-id entry) entry all-table)
                (setq head-id (che-session-entry-id entry))
                (push trimmed valid-lines))
            (error
             ;; Quarantine incomplete trailing line after crash
             (if (>= idx (1- total))
                 (setq healed-warning (format "Truncated trailing line repaired in %s" ev-path))
               (error "Corrupted mid-log JSON at line %d of %s" idx ev-path)))))))
    (when healed-warning
      (che-host-write-file ev-path
                           (if valid-lines
                               (concat (string-join (nreverse valid-lines) "\n") "\n")
                             "")))
    (let* ((active (che-session--rebuild-active-branch all-table head-id))
           (usage (che-usage-create))
           (last-sum nil)
           (sid (or (che-types-alist-get meta-payload 'session_id)
                    (file-name-nondirectory (directory-file-name session-dir))))
           (profile (or (che-types-alist-get meta-payload 'profile) "default"))
           (cwd (or (che-types-alist-get meta-payload 'cwd) default-directory))
           (prov-str (che-types-alist-get meta-payload 'provider))
           (mod-str (che-types-alist-get meta-payload 'model))
           (app-str (che-types-alist-get meta-payload 'approve_mode)))
      (dolist (e active)
        (when (eq (che-session-entry-type e) 'assistant)
          (when-let* ((ua (che-types-alist-get (che-session-entry-payload e) 'usage)))
            (che-types-usage-add usage (che-types-usage-from-alist ua))))
        (when (eq (che-session-entry-type e) 'run_summary)
          (setq last-sum (che-session-entry-payload e))))
      (che-session-create-record
       :id sid
       :profile profile
       :dir (expand-file-name session-dir)
       :cwd cwd
       :project-root (let ((pr (che-types-alist-get meta-payload 'project_root)))
                       (unless (eq pr :null) pr))
       :provider (when (and (stringp prov-str) (not (string-empty-p prov-str)))
                   (intern prov-str))
       :model (unless (eq mod-str :null) mod-str)
       :title (or title-override
                  (let ((tl (che-types-alist-get meta-payload 'title)))
                    (unless (eq tl :null) tl)))
       :approve-mode (if (stringp app-str) (intern app-str) 'default)
       :head-id head-id
       :entries active :entry-tail (last active) :entry-count (length active)
       :last-compaction (cl-find 'compaction active :from-end t :key #'che-session-entry-type)
       :todos (che-session--branch-todos active)
       :all-entries all-table
       :usage-total usage
       :last-summary last-sum
       :pending-tool-calls (che-session--detect-pending-tools active)
       :runtime-meta (list :root root :healed-warning healed-warning)))))

(defun che-session-rename (session new-title)
  "Persistently rename SESSION to NEW-TITLE using an append-only label entry."
  (unless (stringp new-title)
    (error "Session title must be a string"))
  (setf (che-session-title session) new-title)
  (che-session-append
   session 'label
   `((kind . "title") (title . ,new-title)))
  session)

(defun che-session-rewind (session target-entry-id)
  "Rewind SESSION active head to TARGET-ENTRY-ID without rewriting history."
  (unless (gethash target-entry-id (che-session-all-entries session))
    (error "Target entry not found: %s" target-entry-id))
  (che-session-append
   session 'label
   `((kind . "head") (target_id . ,target-entry-id))
   target-entry-id))

(defun che-session-fork (session entry-id &optional new-title)
  "Fork SESSION at ENTRY-ID into a child session copying prefix."
  (let* ((prefix (che-session--rebuild-active-branch
                  (che-session-all-entries session) entry-id))
         (child (che-session-create
                 :profile (che-session-profile session)
                 :cwd (che-session-cwd session)
                 :project-root (che-session-project-root session)
                 :provider (che-session-provider session)
                 :model (che-session-model session)
                 :title (or new-title (che-session-title session))
                 :approve-mode (che-session-approve-mode session)
                 :root (plist-get (che-session-runtime-meta session) :root))))
    (let ((ids (make-hash-table :test 'equal)))
      (dolist (e prefix)
        (let ((type (che-session-entry-type e))
              (payload (che-session-entry-payload e)))
          (unless (memq type '(meta label))
            (when (eq type 'compaction)
              (setq payload (copy-alist payload))
              (dolist (key '(first_kept_id kept_from_id anchor_id))
                (when-let* ((pair (assq key payload)))
                  (setcdr pair (or (gethash (cdr pair) ids) :null)))))
            (puthash (che-session-entry-id e)
                     (che-session-entry-id (che-session-append child type payload)) ids)))))
    child))

(defun che-session-branch (session entry-id user-prompt)
  "Create branch from ENTRY-ID appending USER-PROMPT in same tree."
  (unless (gethash entry-id (che-session-all-entries session))
    (error "Branch parent entry not found: %s" entry-id))
  (che-session-append
   session 'user
   `((content . ,user-prompt) (origin . "human"))
   entry-id))

(defun che-session-list (profile &optional root)
  "Return deduplicated latest metadata alists for sessions in PROFILE."
  (let ((idx-path (che-session--index-path profile root))
        (by-id (make-hash-table :test 'equal))
        (order nil))
    (when (file-regular-p idx-path)
      (dolist (line (split-string (che-host-read-file idx-path) "\n" t))
        (condition-case nil
            (let* ((row (che-host-json-decode line))
                   (sid (che-types-alist-get row 'session_id)))
              (when sid
                (unless (gethash sid by-id)
                  (push sid order))
                (puthash sid row by-id)))
          (error nil))))
    (let ((out nil))
      (dolist (sid order)
        (push (gethash sid by-id) out))
      out)))

(defun che-session-latest (profile &optional root)
  "Open the most recently updated session in PROFILE, or nil."
  (let* ((items (che-session-list profile root))
         (sorted (sort items
                       (lambda (a b)
                         (string> (or (che-types-alist-get a 'updated_at) "")
                                  (or (che-types-alist-get b 'updated_at) "")))))
         (top (car sorted)))
    (when top
      (let* ((sid (che-types-alist-get top 'session_id))
             (dir (expand-file-name sid (che-config-profile-subdir profile "sessions" root))))
        (when (file-directory-p dir)
          (che-session-open dir root))))))

(provide 'che-session)
;;; che-session.el ends here
