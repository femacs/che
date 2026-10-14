;;; che-project.el --- Project instruction discovery -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Author: che contributors
;; Keywords: chat, project, agents.md

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Project instruction discovery: shared user sources and an optional
;; application-global file first, then AGENTS.md files from
;; the filesystem root down to the start directory, root-most first.
;; Content is merged with source annotations and capped in size.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'che-context-resident)
(require 'che-work-context)

(defcustom che-project-agents-file-names '("AGENTS.md" "AGENTS.MD" "agents.md"
                                             "CLAUDE.md" "CLAUDE.MD" "claude.md")
  "File names considered project instruction files, in priority order."
  :type '(repeat string)
  :group 'chat)

(defcustom che-project-global-agents-file (expand-file-name "AGENTS.md" "~/.che/")
  "Optional global project instructions file included before local ones."
  :type 'file
  :group 'chat)

(defcustom che-project-shared-agents-files
  (list (expand-file-name "~/.agents/AGENTS.md")
        (expand-file-name "~/.config/che.md"))
  "Shared user instruction files loaded before application and project rules.
Only these explicit files are read; their Markdown links are not traversed."
  :type '(repeat file)
  :group 'chat)

(defun che-project--global-files ()
  "Return existing canonical shared and application-global instruction files."
  (delete-dups
   (mapcar #'file-truename
           (seq-filter #'file-exists-p
                       (delq nil (append che-project-shared-agents-files
                                         (list che-project-global-agents-file)))))))

(defun che-project--global-source-p (file)
  "Return non-nil when FILE belongs to configured user-global sources."
  (member (file-truename file) (che-project--global-files)))

(defcustom che-project-instructions-max-chars 32768
  "Maximum characters of merged project instructions."
  :type 'integer
  :group 'chat)

(defcustom che-project-instruction-max-depth 8
  "Maximum explicit instruction dependency depth."
  :type 'integer :group 'chat)

(defcustom che-project-instruction-max-files 64
  "Maximum instruction graph source files."
  :type 'integer :group 'chat)

(defcustom che-project-instruction-max-bytes (* 256 1024)
  "Maximum source bytes read for one instruction graph."
  :type 'integer :group 'chat)

(defun che-project--agents-file-in (directory)
  "Return the first existing project instruction file in DIRECTORY, or nil."
  (seq-find (lambda (path) (file-exists-p path))
            (mapcar (lambda (name) (expand-file-name name directory))
                    che-project-agents-file-names)))

(defun che-project-collect-agents-files (start-directory)
  "Collect project instruction files above START-DIRECTORY.
Walks from START-DIRECTORY up to the filesystem root and returns
paths root-most first, without duplicates."
  (let ((dir (file-truename start-directory))
        (files nil))
    (while dir
      (when-let ((found (che-project--agents-file-in dir)))
        (unless (member found files)
          (push found files)))
      (let ((parent (file-name-directory (directory-file-name dir))))
        (setq dir (and parent
                       (not (equal parent dir))
                       parent))))
    files))

(defun che-project--instruction-files (start-directory)
  "Return the instruction files that apply to START-DIRECTORY."
  (delete-dups
   (append
    (che-project--global-files)
    (mapcar #'file-truename
            (che-project-collect-agents-files start-directory)))))

(defun che-project--merge-files (files)
  "Return FILES read and joined with a source annotation each, or nil."
  (when files
    (string-join
     (mapcar
      (lambda (file)
        (format ";; Project instructions from %s:\n%s"
                file
                (string-trim-right
                 (with-temp-buffer
                   (insert-file-contents file)
                   (buffer-string)))))
      files)
     "\n\n")))

(defun che-project--merged-text (start-directory)
  "Return the merged instruction files for START-DIRECTORY, or nil."
  (che-project--merge-files
   (che-project--instruction-files start-directory)))

;; ------------------------------------------------------------------
;; Caching
;; ------------------------------------------------------------------
;;
;; Instructions are asked for once per request, and every request used to
;; read every applicable AGENTS.md off disk and run the resident-span
;; partition over the result.  On this machine that is two files totalling
;; some 20KB to 30KB, which measured at a handful of milliseconds -- small
;; on its own, but repeated work either way, and the garbage it produces is
;; the kind that buys a collection pause somewhere in the send path.
;;
;; The walk that finds the files is not cached, only their contents: it is
;; under a millisecond, and skipping it would miss an AGENTS.md newly added
;; in an intermediate directory.  So a hit still notices a new file, a
;; removed one, and a changed one, and only saves the reading and the
;; parsing.

(defvar che-project--cache (make-hash-table :test 'equal)
  "Cache of parsed instructions, keyed by start directory.

Each value is a list of (STAMPS . RESULT), where STAMPS identifies the
files that were read and their modification times.")

(defvar che-project--graph-cache (make-hash-table :test 'equal)
  "Instruction graphs keyed by canonical target directory.")

(defun che-project--graph-config-identity ()
  "Return configuration fields that change instruction graph semantics."
  (list che-project-agents-file-names che-project-global-agents-file
        che-project-shared-agents-files
        che-project-instruction-max-depth che-project-instruction-max-files
        che-project-instruction-max-bytes))

(defun che-project--stamps (files)
  "Return an identity for FILES that changes when any of them does."
  (mapcar (lambda (file)
            (cons file
                  (file-attribute-modification-time
                   (file-attributes file))))
          files))

(defun che-project-cache-clear ()
  "Forget cached project instructions.

Rarely needed: a changed, added or removed file is noticed on its own.
This exists for a file whose modification time does not move, which a
coarse filesystem clock can produce for two writes in the same second."
  (interactive)
  (clrhash che-project--cache)
  (clrhash che-project--graph-cache))

(defun che-project--stamps-current-p (stamps)
  "Return non-nil when every path in STAMPS still has the recorded time."
  (and stamps
       (seq-every-p
        (lambda (entry)
          (and (file-exists-p (car entry))
               (equal (cdr entry)
                      (file-attribute-modification-time
                       (file-attributes (car entry))))))
        stamps)))

(defun che-project--root (directory files)
  "Return the trusted project root for DIRECTORY and primary FILES."
  (file-name-as-directory
   (file-truename
    (or (locate-dominating-file directory ".git")
        (when-let* ((local
                     (seq-find
                      (lambda (file)
                        (not (che-project--global-source-p file)))
                      files)))
          (file-name-directory local))
        directory))))

(defun che-project--directive-includes (content)
  "Return explicit dependency paths and diagnostics parsed from CONTENT."
  (let ((start 0) includes diagnostics)
    (while (string-match
            "<!-- che-agents:[[:space:]]*\\({[^\n]*}\\)[[:space:]]*-->"
            content start)
      (setq start (match-end 0))
      (condition-case err
          (let* ((data (json-parse-string (match-string 1 content)
                                          :object-type 'alist
                                          :array-type 'list
                                          :null-object nil :false-object nil))
                 (paths (alist-get 'include data)))
            (if (and (listp paths) (seq-every-p #'stringp paths))
                (setq includes (append includes paths))
              (push '(:type malformed-include :reason "include must be strings")
                    diagnostics)))
        (error
         (push (list :type 'malformed-include
                     :reason (error-message-string err)) diagnostics))))
    (list :includes includes :diagnostics (nreverse diagnostics))))

(defun che-project--resolve-include (declaring path project-root &optional workspace read-root)
  "Resolve PATH from DECLARING using PROJECT-ROOT and explicit READ-ROOT.
WORKSPACE maps source-local dependencies to their current worktree copies."
  (let* ((candidate
          (if (string-prefix-p "/" path)
              (expand-file-name (substring path 1) project-root)
            (expand-file-name path (file-name-directory declaring))))
         (source (plist-get workspace :source-root))
         (counterpart
          (and source (file-in-directory-p candidate source)
               (expand-file-name (file-relative-name candidate source)
                                 (plist-get workspace :path))))
         (mapped (and counterpart (file-exists-p counterpart)))
         (resolved (cond (mapped (file-truename counterpart))
                         ((file-exists-p candidate) (file-truename candidate)))))
    (when (and resolved (file-regular-p resolved)
               (file-in-directory-p resolved
                                    (if mapped (plist-get workspace :path)
                                      (or read-root project-root))))
      resolved)))

(defun che-project--owned-rule-workspace (directory session-id)
  "Return the Session-owned instruction mapping for DIRECTORY, or nil.
This reads registry identity only, never invokes Git or grants effects."
  (when (and session-id (require 'che-workspace nil t))
    (when-let* ((record (che-workspace-get session-id))
                (_ (equal session-id (che-workspace-session-id record)))
                (_ (memq (che-workspace-status record) '(owned-active dirty)))
                (source (che-workspace-source-root record))
                (path (che-workspace-path record))
                (_ (and (file-directory-p source) (file-directory-p path)))
                (source (file-name-as-directory (file-truename source)))
                (path (file-name-as-directory (file-truename path)))
                (_ (che-work-context--inside-p directory path)))
      (list :id (che-workspace-id record) :session-id session-id
            :source-root source :path path))))

(defun che-project--workspace-instruction-files (target workspace)
  "Discover one priority-selected rule graph for TARGET and WORKSPACE."
  (let* ((source (plist-get workspace :source-root))
         (path (plist-get workspace :path))
         (files (append
                 (che-project--global-files)
                 (seq-remove
                  (lambda (file) (che-work-context--inside-p file source))
                  (che-project-collect-agents-files source))
                 (seq-remove
                  (lambda (file) (or (che-work-context--inside-p file path)
                                     (che-work-context--inside-p file source)))
                  (che-project-collect-agents-files path))))
         (directory target) local)
    (while (and directory (che-work-context--inside-p directory path))
      (let* ((original (expand-file-name (file-relative-name directory path) source))
             (selected
              (seq-some
               (lambda (name)
                 (seq-find #'file-exists-p
                           (list (expand-file-name name directory)
                                 (expand-file-name name original))))
               che-project-agents-file-names)))
        (when selected (push selected local)))
      (setq directory (file-name-directory (directory-file-name directory))))
    (delete-dups (mapcar #'file-truename (append files local)))))

(defun che-project--rule-location (file root workspace)
  "Return logical scope and explicit read root for FILE in ROOT/WORKSPACE."
  (let* ((directory (file-name-directory file))
         (source (plist-get workspace :source-root))
         (path (plist-get workspace :path))
         (original (and source (not (che-work-context--inside-p directory path))
                        (che-work-context--inside-p directory source)))
         (ancestor (and source (che-work-context--inside-p source directory)
                        (not (che-work-context--inside-p directory path)))))
    (list :scope-id (cond (original
                          (expand-file-name (file-relative-name directory source) path))
                         (ancestor path) (t directory))
          :read-root (cond (original source)
                           ((not (che-work-context--inside-p directory root)) directory)
                           (t root)))))

(defun che-project--source-fragments
    (file content scope scope-id authority priority metadata)
  "Return independently attributable context fragments for FILE and CONTENT."
  (let* ((parts (che-context-resident-partition content))
         ;; One source can be observed both at its physical directory and at an
         ;; owned worktree's logical directory in the same request.  Do not let
         ;; the former suppress the latter before scope selection.
         (digest (secure-hash 'sha256 (prin1-to-string (list file scope scope-id))))
         fragments)
    (dolist (entry `((protected . ,(plist-get parts :resident))
                     (compactable . ,(plist-get parts :compactable))))
      (when-let ((payload (cdr entry)))
        (push
         (che-context-fragment-validate
          (che-context-fragment-create
           :id (format "instruction:%s:%s" digest (car entry))
           :kind 'instruction :authority authority
           :source-kind 'agents-file :source-id file :source-path file
           :scope scope :scope-id scope-id :priority priority
           :residency (car entry)
           :budget-policy (if (eq (car entry) 'protected) 'preserve 'compact)
           :payload payload :status 'active
           :metadata (append metadata `((region . ,(car entry))))))
         fragments)))
    (nreverse fragments)))

(defun che-project--build-instruction-graph (start-directory primary-files &optional workspace)
  "Build a bounded instruction graph for START-DIRECTORY and PRIMARY-FILES."
  (let* ((root (or (plist-get workspace :path)
                   (che-project--root start-directory primary-files)))
         (queue
          (mapcar
           (lambda (file)
             (let ((global (che-project--global-source-p file))
                   (location (che-project--rule-location file root workspace)))
               (list :file (file-truename file) :parent nil :depth 0
                     :global global
                     :scope (if global 'global 'directory)
                     :scope-id (unless global (plist-get location :scope-id))
                     :read-root (plist-get location :read-root)
                     :include-root (if (and workspace
                                            (not (che-work-context--inside-p
                                                  file (plist-get workspace :path))))
                                       (plist-get workspace :source-root) root)
                     :authority (if global 'user 'project))))
           primary-files))
         (seen (make-hash-table :test 'equal))
         fragments edges diagnostics source-files include-bindings
         (bytes 0) (order 0))
    (while queue
      (let* ((entry (pop queue))
             (file (plist-get entry :file))
             (parent (plist-get entry :parent))
             (depth (plist-get entry :depth))
             (global (plist-get entry :global))
             (read-root (plist-get entry :read-root))
             (include-root (plist-get entry :include-root))
             (scope (plist-get entry :scope))
             (scope-id (plist-get entry :scope-id))
             (authority (plist-get entry :authority)))
        (cond
         ((gethash file seen)
          (when parent (push (cons parent file) edges)))
         ((>= (hash-table-count seen) che-project-instruction-max-files)
          (push (list :type 'file-limit :path file) diagnostics))
         ((> depth che-project-instruction-max-depth)
          (push (list :type 'depth-limit :path file :parent parent) diagnostics))
         (t
          (puthash file t seen)
          (let ((size (file-attribute-size (file-attributes file))))
            (if (> (+ bytes size) che-project-instruction-max-bytes)
                (push (list :type 'byte-limit :path file) diagnostics)
              (setq bytes (+ bytes size) order (1+ order))
              (let* ((content (with-temp-buffer
                                (insert-file-contents file)
                                (buffer-string)))
                     (parsed (che-project--directive-includes content)))
                (push file source-files)
                (when parent (push (cons parent file) edges))
                (dolist (fragment
                         (reverse
                          (che-project--source-fragments
                           file content scope scope-id authority
                           (or (plist-get entry :priority) order)
                           `((depth . ,depth) (parent . ,parent)
                             (projectRoot . ,root)
                             (workspaceId . ,(plist-get workspace :id))))))
                  (push fragment fragments))
                (dolist (diagnostic (plist-get parsed :diagnostics))
                  (push (append diagnostic (list :path file)) diagnostics))
                (dolist (include (plist-get parsed :includes))
                  (let ((resolved
                         (and (not global)
                              (che-project--resolve-include
                               file include include-root workspace read-root))))
                    (unless global
                      (push (list file include include-root read-root resolved) include-bindings))
                    (cond
                     ((null resolved)
                      (push (list :type 'include-refused :path include
                                  :parent file) diagnostics))
                     ((gethash resolved seen)
                      (push (cons file resolved) edges)
                      (push (list :type 'include-cycle-or-duplicate
                                  :path resolved :parent file) diagnostics))
                     (t
                      (setq queue
                            (append queue
                                    (list (list :file resolved :parent file
                                                :depth (1+ depth)
                                                :global nil :scope scope
                                                :read-root read-root
                                                :include-root include-root
                                                :priority (or (plist-get entry :priority) order)
                                                :scope-id scope-id
                                                :authority authority)))))))))))))))
    (list :project-root root
          :fragments (nreverse fragments) :edges (nreverse edges)
          :diagnostics (nreverse diagnostics) :source-files (nreverse source-files)
          :include-bindings (nreverse include-bindings) :source-bytes bytes)))

(defun che-project-instruction-graph (start-directory &optional workspace)
  "Return the cached scoped instruction graph for START-DIRECTORY."
  (let* ((target (file-name-as-directory (file-truename start-directory)))
         (primary (if workspace (che-project--workspace-instruction-files target workspace)
                    (che-project--instruction-files target)))
         (primary-stamps (and primary (che-project--stamps primary)))
         (config (list (che-project--graph-config-identity) workspace))
         (key (list target workspace))
         (entry (gethash key che-project--graph-cache)))
    (if (and entry
             (equal config (plist-get entry :config))
             (equal primary-stamps (plist-get entry :primary-stamps))
             (che-project--stamps-current-p (plist-get entry :source-stamps))
             (seq-every-p
              (lambda (binding)
                (equal (nth 4 binding)
                       (che-project--resolve-include
                        (nth 0 binding) (nth 1 binding) (nth 2 binding)
                        workspace (nth 3 binding))))
              (plist-get (plist-get entry :graph) :include-bindings)))
        (plist-get entry :graph)
      (when primary
        (let* ((graph (che-project--build-instruction-graph target primary workspace))
               (sources (plist-get graph :source-files)))
          (puthash key
                   (list :config config :primary-stamps primary-stamps
                         :source-stamps (che-project--stamps sources)
                         :graph graph)
                   che-project--graph-cache)
          graph)))))

(defun che-project-context-fragments (directories &optional session-id)
  "Discover attributable rules for DIRECTORIES, deduplicating source identity.
Use cached instruction graphs; report their diagnostics for SESSION-ID."
  (let* ((mapping (seq-some (lambda (directory)
                             (and directory (che-project--owned-rule-workspace
                                             directory session-id))) directories))
         ;; Root and cwd are deliberately separate runtime identities.  When
         ;; discovery receives both, observe source-local rules in the owned
         ;; worktree once, rather than also loading the source checkout copy.
         (directories
          (mapcar (lambda (directory)
                    (if (and mapping directory
                             (not (che-work-context--inside-p
                                   directory (plist-get mapping :path)))
                             (che-work-context--inside-p
                              directory (plist-get mapping :source-root)))
                        (expand-file-name
                         (file-relative-name (file-truename directory)
                                             (plist-get mapping :source-root))
                         (plist-get mapping :path))
                      directory)) directories))
         (seen (make-hash-table :test 'equal)) fragments diagnostics (sources 0))
    (dolist (directory (delete-dups (delq nil directories)))
      (when-let* ((graph (che-project-instruction-graph
                         directory (che-project--owned-rule-workspace directory session-id))))
        (setq sources (+ sources (length (plist-get graph :source-files)))
              diagnostics (append diagnostics (plist-get graph :diagnostics)))
        (dolist (fragment (plist-get graph :fragments))
          (unless (gethash (che-context-fragment-id fragment) seen)
            (puthash (che-context-fragment-id fragment) t seen)
            (push fragment fragments)))))
    (when (and fragments session-id)
      (che-event-publish
       (che-event-create
        :type 'instruction-graph-observed :session-id session-id
        :source 'project-context
        :payload `((sourceCount . ,sources)
                   (fragmentCount . ,(length fragments))
                   (diagnosticCount . ,(length diagnostics))
                   (diagnosticTypes
                    . ,(vconcat (delete-dups
                                 (mapcar (lambda (item) (plist-get item :type))
                                         diagnostics))))))))
    (nreverse fragments)))

(defun che-project--render-fragments (fragments)
  "Render FRAGMENTS with source annotations, preserving source identity."
  (when fragments
    (string-join
     (mapcar
      (lambda (fragment)
        (format ";; Project instructions from %s:\n%s"
                (che-context-fragment-source-path fragment)
                (string-trim-right
                 (che-context-fragment-payload fragment))))
      fragments)
     "\n\n")))

(defun che-project--cached (start-directory compute)
  "Return instructions for START-DIRECTORY, calling COMPUTE on a miss."
  (let* ((files (che-project--instruction-files start-directory))
         (stamps (che-project--stamps files))
         ;; The cap is part of the answer, and unlike the file set it
         ;; leaves no trace in the stamps, so a changed cap would
         ;; otherwise be served the old truncation.
         (key (cons start-directory che-project-instructions-max-chars))
         (entry (gethash key che-project--cache)))
    (if (and entry (equal (car entry) stamps))
        (cdr entry)
      (let ((result (funcall compute files)))
        (puthash key (cons stamps result) che-project--cache)
        result))))

(defun che-project-instructions-partitioned (start-directory)
  "Return instructions for START-DIRECTORY split by declared residency.

The result is a plist of `:resident' and `:compactable', either of which
may be nil.  A file marks the spans it needs kept verbatim; see
`che-context-resident-parse' for the syntax.

The size cap applies to the compactable part alone.  Truncating the
merged text by character count, as this once did, cuts whatever happens
to sit at the end -- so a long instructions file lost its last rules
without saying so, which is a worse outcome than summarizing them."
  (when-let* ((graph (che-project-instruction-graph start-directory))
              (fragments (plist-get graph :fragments)))
    (let* ((resident
            (che-project--render-fragments
             (seq-filter
              (lambda (fragment)
                (eq (che-context-fragment-residency fragment) 'protected))
              fragments)))
           (compactable
            (che-project--render-fragments
             (seq-remove
              (lambda (fragment)
                (eq (che-context-fragment-residency fragment) 'protected))
              fragments))))
      (list :resident resident
            :compactable
            (if (and compactable
                     (> (length compactable)
                        che-project-instructions-max-chars))
                (concat (substring compactable
                                   0 che-project-instructions-max-chars)
                        "\n... [project instructions truncated]")
              compactable)
            :fragments (plist-get graph :fragments)
            :diagnostics (plist-get graph :diagnostics)))))

(defun che-project-instructions (start-directory)
  "Return merged project instructions for START-DIRECTORY, or nil.
The global instructions file comes first, then local files from the
filesystem root down to START-DIRECTORY, each with a source annotation.

Declared resident spans come first and are exempt from the
`che-project-instructions-max-chars' cap, so a file that asks for a
rule to be kept verbatim does not lose it to a size limit.  Callers that
can route the two parts differently should use
`che-project-instructions-partitioned' instead."
  (when-let ((parts (che-project-instructions-partitioned start-directory)))
    (let ((pieces (delq nil (list (plist-get parts :resident)
                                  (plist-get parts :compactable)))))
      (and pieces (string-join pieces "\n\n")))))

(provide 'che-project)
;;; che-project.el ends here
