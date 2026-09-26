;;; che-observability-view.el --- Memory, Trace and evaluation views -*- lexical-binding: t; -*-

;;; Commentary:

;; Compact native projections over the M7 public APIs.

;;; Code:

(require 'pp)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'che-memory)
(require 'che-notes)
(require 'che-knowledge)
(require 'che-session)
(require 'che-trace)
(require 'che-eval)

(defun che-observability--insert-value (label value)
  "Insert detail LABEL and VALUE."
  (insert (propertize (concat label "\n") 'face 'bold))
  (insert (if (stringp value) value (pp-to-string value)))
  (unless (bolp) (insert "\n"))
  (insert "\n"))

(defun che-observability--timestamp (milliseconds)
  "Format MILLISECONDS for a compact local display."
  (if (numberp milliseconds)
      (format-time-string "%Y-%m-%d %H:%M:%S"
                          (seconds-to-time (/ milliseconds 1000.0)))
    ""))

(defun che-observability--status-face (status)
  "Return an existing face suitable for STATUS."
  (pcase status
    ((or 'passed 'completed 'active) 'success)
    ((or 'failed 'rejected 'interrupted) 'error)
    ((or 'sensitive 'archived) 'warning)
    (_ 'default)))

;; Memory

(defvar-local che-memory-view-session nil)

(defvar-local che-memory-view-filter 'all
  "Which items the memory view lists: all, resident, dormant or archived.")

(defun che-memory-view--tier (item)
  "Return ITEM's tier as a symbol, marking residency."
  (let ((tier (che-memory-tier item)))
    (if (and (eq tier 'recall)
             (memq item (che-memory-resident-items che-memory-view-session)))
        'resident
      tier)))

(defun che-memory-view--listed-items ()
  "Return the items the current filter shows."
  (let ((items (che-memory-list t)))
    (pcase che-memory-view-filter
      ('resident (seq-filter (lambda (item)
                                (eq (che-memory-view--tier item) 'resident))
                              items))
      ('dormant (seq-filter (lambda (item)
                               (eq (che-memory-tier item) 'dormant))
                             items))
      ('archived (seq-filter (lambda (item)
                                (not (eq (che-memory-item-status item)
                                         'active)))
                              items))
      (_ items))))

(defun che-memory-view--row (item)
  "Return a tabulated row for memory ITEM."
  (let ((status (che-memory-item-status item))
        (sensitivity (che-memory-item-sensitivity item))
        (tier (che-memory-view--tier item)))
    (list
     (che-memory-item-id item)
     (vector
      (truncate-string-to-width
       (replace-regexp-in-string "[\n\r]+" " "
                                 (che-memory-item-content item))
       44 nil nil t)
      (symbol-name (che-memory-item-scope item))
      (propertize (symbol-name tier)
                  'face (che-observability--status-face tier))
      (format "%.2f" (che-memory-item-importance item))
      (format "%.2f" (che-memory-strength item))
      (format "%s" (che-memory-item-recall-count item))
      (che-observability--timestamp (che-memory-item-recalled-at item))
      (format "%.2f" (che-memory-item-confidence item))
      (propertize (symbol-name sensitivity)
                  'face (che-observability--status-face sensitivity))
      (propertize (symbol-name status)
                  'face (che-observability--status-face status))
      (format "%s:%s"
              (che-memory-item-source-kind item)
              (che-memory-item-source-id item))
      (che-observability--timestamp
       (che-memory-item-updated-at item))))))

(defun che-memory-view-cycle-filter ()
  "Cycle which items the memory view lists."
  (interactive)
  (setq che-memory-view-filter
        (pcase che-memory-view-filter
          ('all 'resident)
          ('resident 'dormant)
          ('dormant 'archived)
          (_ 'all)))
  (che-memory-view-refresh)
  (message "Memory view: %s" che-memory-view-filter))

(defun che-memory-view-refresh ()
  "Refresh the structured memory list."
  (interactive)
  (setq tabulated-list-entries
        (mapcar #'che-memory-view--row (che-memory-view--listed-items)))
  (tabulated-list-print t))

(defun che-memory-view-item-at-point ()
  "Return the memory item represented by the current row."
  (when-let* ((id (tabulated-list-get-id)))
    (che-memory-get id)))

(define-derived-mode che-memory-detail-mode special-mode "Chat Memory")

(defun che-memory-view-show-detail ()
  "Open the memory item at point in a read-only detail buffer."
  (interactive)
  (let ((item (che-memory-view-item-at-point)))
    (unless item (user-error "No memory item at point"))
    (let ((buffer (get-buffer-create
                   (format "*chat memory %s*" (che-memory-item-id item)))))
      (with-current-buffer buffer
        (che-memory-detail-mode)
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (propertize (che-memory-item-content item)
                              'face '(:height 1.15 :weight bold))
                  "\n\n")
          (che-observability--insert-value
           "Identity"
           (list :id (che-memory-item-id item)
                 :status (che-memory-item-status item)))
          (che-observability--insert-value
           "Provenance"
           (list :source-kind (che-memory-item-source-kind item)
                 :source-id (che-memory-item-source-id item)
                 :confidence (che-memory-item-confidence item)))
          (che-observability--insert-value
           "Scope and decay"
           (list :scope (che-memory-item-scope item)
                 :scope-id (che-memory-item-scope-id item)
                 :importance (che-memory-item-importance item)
                 :decay (che-memory-item-decay item)
                 :tier (che-memory-tier item)
                 :strength (che-memory-strength item)
                 :sensitivity (che-memory-item-sensitivity item)
                 :expires-at (che-memory-item-expires-at item)))
          (che-observability--insert-value
           "Metadata" (che-memory-item-metadata item))
          (goto-char (point-min))))
      (pop-to-buffer buffer))))

(defun che-memory-view--scope-id (scope)
  "Return a scope ID for SCOPE from the current view session."
  (pcase scope
    ('session
     (or (and che-memory-view-session
              (che-session-id che-memory-view-session))
         (read-string "Session ID: ")))
    ('project
     (or (and che-memory-view-session
              (che-session-working-directory che-memory-view-session))
         (read-directory-name "Project: ")))
    (_ nil)))

(defun che-memory-view-add ()
  "Add one user-reviewed memory item."
  (interactive)
  (let* ((content (read-string "Memory: "))
         (scope (intern
                 (completing-read "Scope: "
                                  '("global" "project" "session")
                                  nil t nil nil "global")))
         (scope-id (che-memory-view--scope-id scope))
         (confidence (read-number "Confidence (0..1): " 1.0))
         (sensitivity
          (intern (completing-read "Sensitivity: "
                                   '("normal" "sensitive")
                                   nil t nil nil "normal")))
         (source-id (read-string "Source ID: " "user:manual")))
    (che-memory-add content :scope scope :scope-id scope-id
                     :confidence confidence :sensitivity sensitivity
                     :source-id source-id)
    (che-memory-view-refresh)))

(defun che-memory-view-edit ()
  "Edit the content of the memory item at point."
  (interactive)
  (let ((item (che-memory-view-item-at-point)))
    (unless item (user-error "No memory item at point"))
    (che-memory-update
     (che-memory-item-id item)
     (list :content
           (read-string "Memory: " (che-memory-item-content item))))
    (che-memory-view-refresh)))

(defun che-memory-view-archive ()
  "Archive the memory item at point."
  (interactive)
  (let ((item (che-memory-view-item-at-point)))
    (unless item (user-error "No memory item at point"))
    (when (yes-or-no-p (format "Archive %s? " (che-memory-item-id item)))
      (che-memory-archive (che-memory-item-id item))
      (che-memory-view-refresh))))

(defun che-memory-view-delete ()
  "Permanently delete the memory item at point."
  (interactive)
  (let ((item (che-memory-view-item-at-point)))
    (unless item (user-error "No memory item at point"))
    (when (yes-or-no-p (format "Delete %s permanently? "
                               (che-memory-item-id item)))
      (che-memory-delete (che-memory-item-id item))
      (che-memory-view-refresh))))

(defun che-memory-view-merge ()
  "Merge the item at point with another memory item."
  (interactive)
  (let ((first (che-memory-view-item-at-point)))
    (unless first (user-error "No memory item at point"))
    (let* ((ids (delete (che-memory-item-id first)
                        (mapcar #'che-memory-item-id
                                (che-memory-list t))))
           (_ (unless ids (user-error "No other memory item to merge")))
           (second (completing-read "Merge with: " ids nil t))
           (content (read-string "Merged memory: "
                                 (che-memory-item-content first))))
      (che-memory-merge (list (che-memory-item-id first) second) content)
      (che-memory-view-refresh))))

(defun che-memory-view-search (query)
  "Show every memory item matching QUERY, with the reason each was excluded."
  (interactive (list (read-string "Memory search: ")))
  (let* ((hits (car (che-memory-recall query "exhaustive"
                                        che-memory-view-session)))
         (block (or (che-memory-format-hits hits t)
                    "No memory item matches.")))
    (let ((buffer (get-buffer-create "*chat memory search*")))
      (with-current-buffer buffer
        (special-mode)
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert block)
          (goto-char (point-min))))
      (pop-to-buffer buffer))))

(defun che-memory-view-accept ()
  "Adopt the inferred memory item at point so it may reach every request."
  (interactive)
  (let* ((item (che-memory-view-item-at-point))
         (id (che-memory-item-id item)))
    (che-memory-accept id)
    (che-memory-view-refresh)
    (message "Accepted %s" id)))

(defun che-memory-view-promote ()
  "Raise the importance of the item at point by one step."
  (interactive)
  (let* ((item (che-memory-view-item-at-point))
         (importance (che-memory-item-importance item))
         (raised (min 1.0 (+ importance 0.1))))
    (che-memory-update (che-memory-item-id item)
                        (list :importance raised))
    (che-memory-view-refresh)
    (message "Importance %.2f -> %.2f" importance raised)))

(define-derived-mode che-memory-view-mode tabulated-list-mode "Chat Memory"
  "Major mode for reviewing structured memory."
  (setq tabulated-list-format
        [("Memory" 44 t) ("Scope" 9 t) ("Tier" 9 t) ("Imp" 5 t)
         ("Strength" 9 t) ("Recalls" 8 t) ("Recalled" 19 t)
         ("Conf" 5 t) ("Sensitivity" 12 t) ("Status" 10 t)
         ("Source" 28 t) ("Updated" 19 t)])
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header))

(define-key che-memory-view-mode-map (kbd "g") #'che-memory-view-refresh)
(define-key che-memory-view-mode-map (kbd "RET") #'che-memory-view-show-detail)
(define-key che-memory-view-mode-map (kbd "a") #'che-memory-view-add)
(define-key che-memory-view-mode-map (kbd "e") #'che-memory-view-edit)
(define-key che-memory-view-mode-map (kbd "m") #'che-memory-view-merge)
(define-key che-memory-view-mode-map (kbd "x") #'che-memory-view-archive)
(define-key che-memory-view-mode-map (kbd "D") #'che-memory-view-delete)
(define-key che-memory-view-mode-map (kbd "f")
            #'che-memory-view-cycle-filter)
(define-key che-memory-view-mode-map (kbd "+") #'che-memory-view-promote)
(define-key che-memory-view-mode-map (kbd "c") #'che-memory-view-accept)
(define-key che-memory-view-mode-map (kbd "s") #'che-memory-view-search)

;;;###autoload
(defun che-memory-view-open (&optional session)
  "Open structured memory review, scoped with optional SESSION."
  (interactive)
  (let ((buffer (get-buffer-create "*chat memory*")))
    (with-current-buffer buffer
      (che-memory-view-mode)
      (setq che-memory-view-session
            (or session (and (boundp 'che--current-session)
                             che--current-session)))
      (che-memory-view-refresh))
    (pop-to-buffer buffer)))

;; Notes

(defvar-local che-notes-view-category nil
  "Category the notes view lists, or nil for every category.")

(defvar-local che-notes-view-topic nil
  "Topic the notes view requires, or nil for notes with any topic.")

(defvar-local che-notes-view-header 'all
  "Which header states the notes view lists: all, valid or invalid.")

(defun che-notes-view--notes ()
  "Return the notes the current filters select."
  (let ((notes (che-notes-list)))
    (when che-notes-view-category
      (setq notes (seq-filter
                   (lambda (note)
                     (equal che-notes-view-category
                            (che-notes-note-category note)))
                   notes)))
    (when che-notes-view-topic
      (setq notes (seq-filter
                   (lambda (note)
                     (seq-some (lambda (topic)
                                 (equal (downcase che-notes-view-topic)
                                        (downcase topic)))
                               (che-notes-note-topics note)))
                   notes)))
    (pcase che-notes-view-header
      ('valid (seq-filter (lambda (note)
                            (eq (che-notes-note-state note) 'valid))
                          notes))
      ('invalid (seq-filter (lambda (note)
                              (eq (che-notes-note-state note) 'invalid))
                            notes))
      (_ notes))))

(defun che-notes-view--row (note)
  "Return a tabulated row for NOTE."
  (let* ((state (che-notes-note-state note))
         (face (pcase state
                 ('valid 'success)
                 ('invalid 'error)
                 (_ 'default))))
    (list
     (che-notes-note-path note)
     (vector
      (format "%s/%s" (che-notes-note-category note)
              (che-notes-note-slug note))
      (truncate-string-to-width (che-notes-note-title note) 40 nil nil t)
      (symbol-name (che-notes-note-kind note))
      (mapconcat #'identity (or (che-notes-note-topics note) nil) ",")
      (format "%d" (che-notes-note-bytes note))
      (che-observability--timestamp (che-notes-note-mtime note))
      (propertize (symbol-name state) 'face face)))))

(defun che-notes-view-refresh ()
  "Refresh the notes list from the files."
  (interactive)
  (setq tabulated-list-entries
        (mapcar #'che-notes-view--row (che-notes-view--notes)))
  (tabulated-list-print t)
  (message "Notes: %d shown%s%s"
           (length tabulated-list-entries)
           (if che-notes-view-category
               (format ", category %s" che-notes-view-category)
             "")
           (if che-notes-view-topic
               (format ", topic %s" che-notes-view-topic)
             "")))

(defun che-notes-view-note-at-point ()
  "Return the note represented by the current row."
  (let ((id (tabulated-list-get-id)))
    (unless id (user-error "No note at point"))
    (che-notes--note-from-file id)))

(defun che-notes-view-open-note ()
  "Open the note at point in its own buffer."
  (interactive)
  (find-file (che-notes-note-path (che-notes-view-note-at-point))))

(defun che-notes-view-filter-category (category)
  "List only CATEGORY; an empty answer lists every category."
  (interactive (list (read-string "Category (empty for all): ")))
  (setq che-notes-view-category
        (and (not (string-empty-p (string-trim category)))
             (string-trim category)))
  (che-notes-view-refresh))

(defun che-notes-view-filter-topic (topic)
  "List only notes with TOPIC; an empty answer clears the filter."
  (interactive (list (read-string "Topic (empty for all): ")))
  (setq che-notes-view-topic
        (and (not (string-empty-p (string-trim topic)))
             (string-trim topic)))
  (che-notes-view-refresh))

(defun che-notes-view-cycle-header ()
  "Cycle which header states the notes view lists."
  (interactive)
  (setq che-notes-view-header
        (pcase che-notes-view-header
          ('all 'valid)
          ('valid 'invalid)
          (_ 'all)))
  (che-notes-view-refresh)
  (message "Notes view: %s headers" che-notes-view-header))

(defun che-notes-view-create (category title)
  "Create a note in CATEGORY with TITLE and open it."
  (interactive (list (read-string "Category: ")
                     (read-string "Title: ")))
  (let ((note (che-notes-create category title "")))
    (che-notes-index-rebuild)
    (che-notes-view-refresh)
    (find-file (che-notes-note-path note))))

(defun che-notes-view-rebuild ()
  "Rebuild the derived index and refresh the list."
  (interactive)
  (che-notes-index-rebuild)
  (che-notes-view-refresh))

(defun che-notes-view-index-status ()
  "Report how many notes the store holds and how many headers are invalid."
  (interactive)
  (let* ((notes (che-notes-list))
         (invalid (seq-count (lambda (note)
                               (eq (che-notes-note-state note) 'invalid))
                             notes)))
    (message "Notes: %d total, %d with an invalid header."
             (length notes) invalid)))

(define-derived-mode che-notes-view-mode tabulated-list-mode "Chat Notes"
  "Major mode for browsing topical notes."
  (setq tabulated-list-format
        [("Note" 32 t) ("Title" 40 t) ("Kind" 11 t) ("Topics" 24 t)
         ("Bytes" 7 t) ("Updated" 19 t) ("Header" 8 t)])
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header))

(define-key che-notes-view-mode-map (kbd "g") #'che-notes-view-rebuild)
(define-key che-notes-view-mode-map (kbd "RET") #'che-notes-view-open-note)
(define-key che-notes-view-mode-map (kbd "c") #'che-notes-view-filter-category)
(define-key che-notes-view-mode-map (kbd "t") #'che-notes-view-filter-topic)
(define-key che-notes-view-mode-map (kbd "h") #'che-notes-view-cycle-header)
(define-key che-notes-view-mode-map (kbd "n") #'che-notes-view-create)
(define-key che-notes-view-mode-map (kbd "i") #'che-notes-view-index-status)

;;;###autoload
(defun che-notes-view-open ()
  "Open the notes browser."
  (interactive)
  (let ((buffer (get-buffer-create "*chat notes*")))
    (with-current-buffer buffer
      (che-notes-view-mode)
      (che-notes-view-refresh))
    (pop-to-buffer buffer)))


;; Knowledge

(defun che-knowledge-view--rows ()
  "Return one row per mounted source, refusal and stale reference."
  (let ((mounted (che-knowledge-mount))
        (catalog (ignore-errors (che-knowledge--read-catalog)))
        (rows nil))
    (dolist (source mounted)
      (push (list (format "source:%s" (alist-get 'id source))
                  (vector "source"
                          (alist-get 'id source)
                          (format "%s" (alist-get 'revision source))
                          (format "%s (%d pages%s%s)"
                                  (alist-get 'title source)
                                  (alist-get 'pageCount source)
                                  (if (eq t (alist-get 'indexed source))
                                      ""
                                    ", no index")
                                  (if (> (alist-get 'missing source) 0)
                                      (format ", %d missing"
                                              (alist-get 'missing source))
                                    ""))
                          (format "%d" (alist-get 'pageCount source))))
            rows))
    (dolist (entry (alist-get 'rejected catalog))
      (push (list (format "refused:%s" (alist-get 'id entry))
                  (vector (propertize "refused" 'face 'error)
                          (format "%s" (alist-get 'id entry))
                          "-"
                          (format "%s" (alist-get 'reason entry))
                          "-"))
            rows))
    (dolist (entry (che-knowledge-stale-sources))
      (push (list (format "stale:%s" (alist-get 'note entry))
                  (vector (propertize "stale" 'face 'warning)
                          (format "%s" (alist-get 'source entry))
                          (format "%s -> %s" (alist-get 'cited entry)
                                  (alist-get 'mounted entry))
                          (format "%s cites a revision that is gone"
                                  (alist-get 'note entry))
                          "-"))
            rows))
    (nreverse rows)))

(defun che-knowledge-view-refresh ()
  "Reload the mount state, then refresh the list."
  (interactive)
  (ignore-errors (che-knowledge-reload))
  (setq tabulated-list-entries (che-knowledge-view--rows))
  (tabulated-list-print t)
  (message "Knowledge: %d rows" (length tabulated-list-entries)))

(defun che-knowledge-view-row-at-point ()
  "Return the row at point as (ID . COLUMNS)."
  (let ((id (tabulated-list-get-id)))
    (unless id (user-error "No knowledge row at point"))
    id))

(defun che-knowledge-view-show-detail ()
  "Show the row at point in a read-only detail buffer."
  (interactive)
  (let* ((id (che-knowledge-view-row-at-point))
         (source (and (string-prefix-p "source:" id)
                      (che-knowledge-source (substring id 7))))
         (catalog (and (string-prefix-p "refused:" id)
                       (ignore-errors (che-knowledge--read-catalog))))
         (refusal (and catalog
                       (seq-find (lambda (entry)
                                   (equal (substring id 8)
                                          (alist-get 'id entry)))
                                 (alist-get 'rejected catalog))))
         (buffer (get-buffer-create (format "*chat knowledge %s*" id))))
    (with-current-buffer buffer
      (special-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert
         (cond (source (pp-to-string source))
               (refusal (pp-to-string refusal))
               (t id)))
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

(defun che-knowledge-view-open-root ()
  "Open the mounted source's directory in Dired."
  (interactive)
  (let ((id (che-knowledge-view-row-at-point)))
    (unless (string-prefix-p "source:" id)
      (user-error "Only a mounted source has a directory"))
    (let ((source (che-knowledge-source (substring id 7))))
      (unless source (user-error "No mounted source named %s" (substring id 7)))
      (dired (alist-get 'root source)))))

(defun che-knowledge-view-search (text)
  "Search the mounted index for TEXT and show the answer in its own buffer."
  (interactive (list (read-string "Knowledge search: ")))
  (let ((buffer (get-buffer-create "*chat knowledge search*")))
    (with-current-buffer buffer
      (special-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (che-knowledge-tool-search text))
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

(define-derived-mode che-knowledge-view-mode tabulated-list-mode "Chat Knowledge"
  "Major mode for reviewing mounted knowledge sources."
  (setq tabulated-list-format
        [("Kind" 9 t) ("Source" 20 t) ("Revision" 12 t)
         ("Detail" 56 t) ("Pages" 7 t)])
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header))

(define-key che-knowledge-view-mode-map (kbd "g")
            #'che-knowledge-view-refresh)
(define-key che-knowledge-view-mode-map (kbd "RET")
            #'che-knowledge-view-show-detail)
(define-key che-knowledge-view-mode-map (kbd "o")
            #'che-knowledge-view-open-root)
(define-key che-knowledge-view-mode-map (kbd "s")
            #'che-knowledge-view-search)

;;;###autoload
(defun che-knowledge-view-open ()
  "Open the knowledge mount browser."
  (interactive)
  (let ((buffer (get-buffer-create "*chat knowledge*")))
    (with-current-buffer buffer
      (che-knowledge-view-mode)
      (che-knowledge-view-refresh))
    (pop-to-buffer buffer)))


;; Trace

(defvar-local che-trace-view-trace nil)

(defun che-trace-view--row (turn)
  "Return a tabulated row for TURN."
  (list
   (che-trace-turn-id turn)
   (vector
    (format "%s" (che-trace-turn-id turn))
    (propertize (symbol-name (che-trace-turn-status turn))
                'face (che-observability--status-face
                       (che-trace-turn-status turn)))
    (format "%s" (or (che-trace-turn-duration-ms turn) "-"))
    (format "%s" (or (che-trace-turn-first-output-ms turn) "-"))
    (format "%s" (or (alist-get 'total_tokens
                                (che-trace-turn-tokens turn)) 0))
    (format "%s" (or (alist-get 'tools (che-trace-turn-counts turn)) 0))
    (format "%s" (or (alist-get 'approvals
                                (che-trace-turn-counts turn)) 0))
    (format "%s" (length (che-trace-turn-task-ids turn))))))

(defun che-trace-view-refresh ()
  "Reconstruct and refresh the current Trace."
  (interactive)
  (unless che-trace-view-trace (user-error "No Trace session"))
  (setq che-trace-view-trace
        (che-trace-reconstruct
         (che-trace-session-id che-trace-view-trace))
        tabulated-list-entries
        (mapcar #'che-trace-view--row
                (che-trace-turns che-trace-view-trace)))
  (tabulated-list-print t))

(define-derived-mode che-trace-detail-mode special-mode "Chat Trace")

(defun che-trace-view-show-detail ()
  "Show the complete bounded Trace projection."
  (interactive)
  (unless che-trace-view-trace (user-error "No Trace loaded"))
  (let ((buffer (get-buffer-create
                 (format "*chat trace %s detail*"
                         (che-trace-session-id che-trace-view-trace)))))
    (with-current-buffer buffer
      (che-trace-detail-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize
                 (format "Session %s" (che-trace-session-id
                                       che-trace-view-trace))
                 'face '(:height 1.25 :weight bold))
                "\n\n")
        (che-observability--insert-value
         "Summary" (che-trace-to-json-data che-trace-view-trace))
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

(defun che-trace-view-export ()
  "Write the current bounded Trace projection as JSON."
  (interactive)
  (unless che-trace-view-trace (user-error "No Trace loaded"))
  (let ((file (read-file-name "Export Trace: " nil nil nil
                              (format "%s-trace.json"
                                      (che-trace-session-id
                                       che-trace-view-trace)))))
    (with-temp-file file
      (insert (che-trace-export-json che-trace-view-trace)))
    (message "Trace exported to %s" file)))

(defun che-trace-view-compare ()
  "Compare the current Trace with another session."
  (interactive)
  (unless che-trace-view-trace (user-error "No Trace loaded"))
  (let* ((other-id (read-string "Other session ID: "))
         (comparison
          (che-trace-compare che-trace-view-trace
                              (che-trace-reconstruct other-id)))
         (buffer (get-buffer-create "*chat trace comparison*")))
    (with-current-buffer buffer
      (special-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (pp-to-string comparison))
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

(define-derived-mode che-trace-view-mode tabulated-list-mode "Chat Trace"
  "Major mode for inspecting reconstructed Turn traces."
  (setq tabulated-list-format
        [("Turn" 12 t) ("Status" 12 t) ("Duration ms" 12 t)
         ("First output" 13 t) ("Tokens" 10 t) ("Tools" 7 t)
         ("Approvals" 10 t) ("Tasks" 7 t)])
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header))

(define-key che-trace-view-mode-map (kbd "g") #'che-trace-view-refresh)
(define-key che-trace-view-mode-map (kbd "RET") #'che-trace-view-show-detail)
(define-key che-trace-view-mode-map (kbd "e") #'che-trace-view-export)
(define-key che-trace-view-mode-map (kbd "c") #'che-trace-view-compare)

;;;###autoload
(defun che-trace-view-open (&optional session-id)
  "Open a reconstructed Trace for SESSION-ID."
  (interactive)
  (let* ((current (and (boundp 'che--current-session)
                       che--current-session))
         (id (or session-id
                 (and current (che-session-id current))
                 (read-string "Session ID: ")))
         (buffer (get-buffer-create (format "*chat trace %s*" id))))
    (with-current-buffer buffer
      (che-trace-view-mode)
      (setq che-trace-view-trace (che-trace-reconstruct id)
            tabulated-list-entries
            (mapcar #'che-trace-view--row
                    (che-trace-turns che-trace-view-trace)))
      (tabulated-list-print t))
    (pop-to-buffer buffer)))

;; Evaluations

(defun che-eval-view--row (result)
  "Return a tabulated row for evaluation RESULT."
  (list
   (che-eval-result-id result)
   (vector
    (che-eval-result-scenario-id result)
    (number-to-string (che-eval-result-scenario-revision result))
    (propertize (symbol-name (che-eval-result-status result))
                'face (che-observability--status-face
                       (che-eval-result-status result)))
    (format "%d/%d"
            (seq-count #'che-eval-check-passed
                       (che-eval-result-checks result))
            (length (che-eval-result-checks result)))
    (number-to-string (che-eval-result-duration-ms result))
    (che-eval-result-fixture-id result)
    (che-observability--timestamp
     (che-eval-result-started-at result)))))

(defun che-eval-view-refresh ()
  "Refresh persisted evaluation results."
  (interactive)
  (setq tabulated-list-entries
        (mapcar #'che-eval-view--row (che-eval-results)))
  (tabulated-list-print t))

(defun che-eval-view-result-at-point ()
  "Return the evaluation result represented by the current row."
  (when-let* ((id (tabulated-list-get-id)))
    (che-eval-load-result id)))

(define-derived-mode che-eval-detail-mode special-mode "Chat Evaluation")

(defun che-eval-view-show-detail ()
  "Open named checks for the evaluation result at point."
  (interactive)
  (let ((result (che-eval-view-result-at-point)))
    (unless result (user-error "No evaluation result at point"))
    (let ((buffer (get-buffer-create
                   (format "*chat evaluation %s*"
                           (che-eval-result-id result)))))
      (with-current-buffer buffer
        (che-eval-detail-mode)
        (let ((inhibit-read-only t))
          (erase-buffer)
          (che-observability--insert-value
           "Result" (che-eval-to-json-data result))
          (goto-char (point-min))))
      (pop-to-buffer buffer))))

(defun che-eval-view-export ()
  "Write the selected bounded evaluation result as JSON."
  (interactive)
  (let ((result (che-eval-view-result-at-point)))
    (unless result (user-error "No evaluation result at point"))
    (let ((file (read-file-name
                 "Export evaluation: " nil nil nil
                 (format "%s.json" (che-eval-result-id result)))))
      (with-temp-file file
        (insert (che-eval-export-json result)))
      (message "Evaluation exported to %s" file))))

(defun che-eval-view-run-all ()
  "Run all deterministic offline Agent scenarios."
  (interactive)
  (let* ((results (che-eval-run-all))
         (failed (seq-count
                  (lambda (result)
                    (eq 'failed (che-eval-result-status result)))
                  results)))
    (che-eval-view-refresh)
    (message "Evaluations: %d run, %d failed" (length results) failed)))

(defun che-eval-view-run-scenario ()
  "Run one registered offline scenario."
  (interactive)
  (let* ((ids (mapcar #'che-eval-scenario-id (che-eval-scenarios)))
         (id (completing-read "Scenario: " ids nil t)))
    (che-eval-run id)
    (che-eval-view-refresh)))

(defun che-eval-view-run-live ()
  "Run registered live scenarios after explicit confirmation."
  (interactive)
  (let ((live
         (seq-filter #'che-eval-scenario-live-p
                     (che-eval-scenarios t))))
    (unless live (user-error "No live evaluation scenarios are registered"))
    (when (yes-or-no-p (format "Run %d live scenarios? " (length live)))
      (mapc #'che-eval-run live)
      (che-eval-view-refresh))))

(defun che-eval-view-compare ()
  "Compare the result at point with another compatible result."
  (interactive)
  (let ((left (che-eval-view-result-at-point)))
    (unless left (user-error "No evaluation result at point"))
    (let* ((candidates
            (seq-remove
             (lambda (result)
               (equal (che-eval-result-id result)
                      (che-eval-result-id left)))
             (che-eval-results (che-eval-result-scenario-id left))))
           (id (completing-read
                "Compare with: "
                (mapcar #'che-eval-result-id candidates) nil t))
           (comparison
            (che-eval-compare left (che-eval-load-result id)))
           (buffer (get-buffer-create "*chat evaluation comparison*")))
      (with-current-buffer buffer
        (special-mode)
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (pp-to-string comparison))
          (goto-char (point-min))))
      (pop-to-buffer buffer))))

(define-derived-mode che-eval-view-mode tabulated-list-mode "Chat Evaluations"
  "Major mode for running and inspecting Agent evaluations."
  (setq tabulated-list-format
        [("Scenario" 32 t) ("Rev" 5 t) ("Status" 10 t)
         ("Checks" 9 t) ("Duration ms" 12 t) ("Fixture" 24 t)
         ("Started" 19 t)])
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header))

(define-key che-eval-view-mode-map (kbd "g") #'che-eval-view-refresh)
(define-key che-eval-view-mode-map (kbd "RET") #'che-eval-view-show-detail)
(define-key che-eval-view-mode-map (kbd "r") #'che-eval-view-run-scenario)
(define-key che-eval-view-mode-map (kbd "R") #'che-eval-view-run-all)
(define-key che-eval-view-mode-map (kbd "L") #'che-eval-view-run-live)
(define-key che-eval-view-mode-map (kbd "c") #'che-eval-view-compare)
(define-key che-eval-view-mode-map (kbd "e") #'che-eval-view-export)

;;;###autoload
(defun che-eval-view-open ()
  "Open persisted Agent evaluation results."
  (interactive)
  (let ((buffer (get-buffer-create "*chat evaluations*")))
    (with-current-buffer buffer
      (che-eval-view-mode)
      (che-eval-view-refresh))
    (pop-to-buffer buffer)))

;; Verification

(defvar-local che-verification-view-results nil)

(defun che-verification-view--row (result)
  "Return a tabulated row for verification RESULT."
  (let ((status (che-code-verify-result-status result))
        (steps (che-code-verify-result-step-results result)))
    (list
     (che-code-verify-result-id result)
     (vector
      (che-code-verify-result-id result)
      (propertize (symbol-name status)
                  'face (che-observability--status-face status))
      (symbol-name (che-code-verify-result-source result))
      (format "%d/%d"
              (cl-count 'passed steps
                        :key #'che-verification-step-result-status)
              (length steps))
      (format "%s" (or (che-code-verify-result-repair-round result) 0))
      (truncate-string-to-width
       (che-code-verify-result-project-root result) 48 nil nil t)))))

(defun che-verification-view-refresh ()
  "Refresh cached and task-backed verification projections."
  (interactive)
  (require 'che-code-verify)
  (setq che-verification-view-results (che-code-verify-list)
        tabulated-list-entries
        (mapcar #'che-verification-view--row
                che-verification-view-results))
  (tabulated-list-print t))

(defun che-verification-view-show-detail ()
  "Show complete bounded evidence for the verification at point."
  (interactive)
  (let* ((id (tabulated-list-get-id))
         (result (and id (che-code-verify-get id))))
    (unless result (user-error "No verification result at point"))
    (let ((buffer (get-buffer-create
                   (format "*chat verification %s*" id))))
      (with-current-buffer buffer
        (special-mode)
        (let ((inhibit-read-only t))
          (erase-buffer)
          (che-observability--insert-value
           "Verification" (che-code-verify-result-data result))
          (goto-char (point-min))))
      (pop-to-buffer buffer))))

(define-derived-mode che-verification-view-mode
  tabulated-list-mode "Chat Verification"
  "Major mode for inspecting project verification evidence."
  (setq tabulated-list-format
        [("Verification" 34 t) ("Status" 11 t) ("Source" 14 t)
         ("Steps" 9 t) ("Repairs" 8 t) ("Project" 48 t)])
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header))

(define-key che-verification-view-mode-map (kbd "g")
            #'che-verification-view-refresh)
(define-key che-verification-view-mode-map (kbd "RET")
            #'che-verification-view-show-detail)

;;;###autoload
(defun che-verification-view-open ()
  "Open project verification results."
  (interactive)
  (require 'che-code-verify)
  (let ((buffer (get-buffer-create "*chat verifications*")))
    (with-current-buffer buffer
      (che-verification-view-mode)
      (che-verification-view-refresh))
    (pop-to-buffer buffer)))

(provide 'che-observability-view)
;;; che-observability-view.el ends here
