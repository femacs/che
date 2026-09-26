;;; che-context-code.el --- Project context for code capability -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Author: che contributors
;; Keywords: chat, code, context

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This module builds the project context a code-capable session sends.
;; It builds context from various sources based on the selected strategy.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'che-code-intelligence)
(require 'che-repo-map)

;; ------------------------------------------------------------------
;; Customization
;; ------------------------------------------------------------------

(defgroup che-context-code nil
  "Project context for a session with code capability."
  :group 'che-code
  :prefix "che-context-code-")

(defcustom che-context-code-token-budgets
  '((minimal . 2000)
    (focused . 4000)
    (balanced . 8000)
    (comprehensive . 16000))
  "Token budgets for each context strategy."
  :type '(alist :key-type symbol :value-type integer)
  :group 'che-context-code)

(defcustom che-context-code-max-file-size (* 100 1024)
  "Maximum file size in bytes to include in context."
  :type 'integer
  :group 'che-context-code)

(defcustom che-context-code-source-priorities
  '(project-instructions  ; Project instruction files like AGENTS.md
    focus-file            ; The file user is currently editing
    imports               ; Imported/required files
    related-symbols       ; Functions/classes referenced
    open-buffers          ; Other open code buffers
    git-modified          ; Recently modified files
    project-structure)    ; File tree overview
  "Priority order for context sources."
  :type '(repeat symbol)
  :group 'che-context-code)

;; ------------------------------------------------------------------
;; Data Structures
;; ------------------------------------------------------------------

(cl-defstruct che-code-context
  "Project context assembled for a code-capable session."
  strategy              ; Context strategy symbol
  budget                ; Token budget
  sources               ; List of context-source structs
  files                 ; List of file-context structs
  symbols               ; List of relevant symbols
  total-tokens          ; Estimated total tokens
  diagnostics)          ; Rebuildable source and truncation evidence

(cl-defstruct che-code-context-source
  "A source of context information."
  type                  ; Source type symbol
  priority              ; Priority number (lower = higher)
  content               ; Content string
  tokens                ; Estimated token count
  metadata)             ; Additional metadata

(cl-defstruct che-code-file-context
  "Context for a single file."
  path                  ; File path
  language              ; Language symbol
  content               ; File content or excerpt
  line-range            ; (start . end) or nil for whole file
  symbols               ; List of symbols defined in file
  size                  ; Content size in characters
  tokens)               ; Estimated token count

;; ------------------------------------------------------------------
;; Token Estimation
;; ------------------------------------------------------------------

(defun che-context-code--estimate-tokens (text)
  "Estimate token count for TEXT.
Uses a simple heuristic: ~4 characters per token on average."
  (max 1 (/ (length text) 4)))

(defun che-context-code--calculate-budget (strategy)
  "Get token budget for STRATEGY."
  (or (cdr (assoc strategy che-context-code-token-budgets))
      8000)) ;; Default to balanced

;; ------------------------------------------------------------------
;; Smart Context Building with Symbol Intelligence
;; ------------------------------------------------------------------

(defun che-context-code-build (code-session)
  "Build context for CODE-SESSION based on its strategy.
Uses symbol index for smart context when available."
  (let* ((strategy (che-code-session-context-strategy code-session))
         (budget (che-context-code--calculate-budget strategy))
         (root (che-code-session-project-root code-session))
         (focus (che-code-session-focus-file code-session))
         (context (make-che-code-context
                   :strategy strategy
                   :budget budget
                   :sources nil
                   :files nil
                   :symbols nil
                   :total-tokens 0
                   :diagnostics nil)))
    (che-context-code--add-project-instructions context code-session)
    (che-context-code--add-intelligence-context context code-session)
    ;; Build context based on strategy
    (pcase strategy
      ('minimal (che-context-code--build-minimal context code-session))
      ('focused (che-context-code--build-focused context code-session))
      ('balanced (che-context-code--build-balanced context code-session))
      ('comprehensive (che-context-code--build-comprehensive context code-session))
      (_ (che-context-code--build-balanced context code-session)))
    ;; Consume only the last complete map.  A refresh runs in timer slices
    ;; and can never delay this request path.
    (when (and root (not (eq strategy 'minimal)))
      (let ((ranked
             (che-repo-map-query
              root
              (list :focus-file focus
                    :query (and focus (file-name-base focus))
                    :token-budget (max 500 (/ budget 3))
                    :limit (if (eq strategy 'comprehensive) 8 4)))))
        (push (list :source 'repo-map
                    :status (plist-get ranked :status)
                    :revision (plist-get ranked :revision)
                    :details (plist-get ranked :diagnostics))
              (che-code-context-diagnostics context))
        (when (eq (plist-get ranked :status) 'ok)
          (dolist (item (plist-get ranked :items))
            (let ((path (plist-get item :path)))
              (unless (or (and focus (string= (file-truename focus) path))
                          (che-context-code--file-in-context-p context path))
                (che-context-code--add-file
                 context path :max-lines 40 :with-outline t)))))))
    (when root (che-repo-map-schedule-refresh root))
    ;; Optimize to fit budget
    (che-context-code--optimize context)
    context))

(defun che-context-code--add-intelligence-context (context code-session)
  "Add warm facade symbol context for CODE-SESSION to CONTEXT."
  (let* ((root (che-code-session-project-root code-session))
         (focus (che-code-session-focus-file code-session))
         (result
          (and root focus
               (che-code-intelligence-query-cached
                'symbols (list :project-root root :path focus)))))
    (when result
      (push (list :source 'code-intelligence
                  :status (plist-get result :status)
                  :backend (plist-get result :backend)
                  :revision (plist-get result :revision)
                  :attempts (plist-get result :attempts))
            (che-code-context-diagnostics context))
      (when (eq (plist-get result :status) 'ok)
        (dolist (item (seq-take (plist-get result :items) 12))
          (push (format ";; Symbol: %s (%s at %s:%d)"
                        (plist-get item :name)
                        (plist-get item :kind)
                        (plist-get item :path)
                        (plist-get item :line))
                (che-code-context-symbols context))))))
  context)

(defun che-context-code--add-project-instructions (context code-session)
  "Add project instruction files from CODE-SESSION into CONTEXT.
Instructions are discovered from the filesystem root down to the
focus file directory (pi style ancestor stacking)."
  (let* ((focus (che-code-session-focus-file code-session))
         (start (or (and focus (file-name-directory focus))
                    (che-code-session-project-root code-session)))
         (content (and (fboundp 'che-project-instructions)
                       start
                       (che-project-instructions start))))
    (when content
      (let* ((formatted (concat
                         ";; Project Instructions\n"
                         ";; Treat these rules as mandatory for work in this project.\n"
                         "```text\n"
                         content
                         (unless (string-suffix-p "\n" content)
                           "\n")
                         "```\n"))
             (tokens (che-context-code--estimate-tokens formatted))
             (source (make-che-code-context-source
                      :type 'project-instructions
                      :priority 0
                      :content formatted
                      :tokens tokens
                      :metadata `((path . ,start)))))
        (push source (che-code-context-sources context))
        (cl-incf (che-code-context-total-tokens context) tokens))))
  context)

(defun che-context-code--add-symbol-context (context code-session index)
  "Add symbol-based context from INDEX to CONTEXT."
  (let ((focus-file (che-code-session-focus-file code-session)))
    (when focus-file
      ;; Get symbols from focus file
      (let ((file-symbols (che-code-intel-get-file-symbols index focus-file)))
        (when file-symbols
          ;; Add related symbols
          (dolist (sym (cl-subseq file-symbols 0 (min 5 (length file-symbols))))
            (let* ((name (che-code-symbol-name sym))
                   (related (che-code-intel-get-related-symbols index name 1)))
              (dolist (rel-name related)
                (unless (string= rel-name name)
                  (let ((rel-syms (che-code-intel-find-definition index rel-name)))
                    (dolist (rel-sym rel-syms)
                      (push (format ";; Related: %s (defined in %s:%d)"
                                    rel-name
                                    (che-code-symbol-file rel-sym)
                                    (che-code-symbol-line rel-sym))
                            (che-code-context-symbols context)))))))))))))

(defun che-context-code--build-minimal (context code-session)
  "Build minimal context: just the focus file."
  (let ((focus-file (che-code-session-focus-file code-session)))
    (when focus-file
      (che-context-code--add-file context focus-file))
    context))

(defun che-context-code--build-focused (context code-session)
  "Build focused context: focus file + related files."
  ;; Add focus file
  (let ((focus-file (che-code-session-focus-file code-session)))
    (when focus-file
      (che-context-code--add-file context focus-file)))
  ;; Add context files
  (dolist (file (che-code-session-context-files code-session))
    (unless (che-context-code--file-in-context-p context file)
      (che-context-code--add-file context file :max-lines 50)))
  context)

(defun che-context-code--build-balanced (context code-session)
  "Build balanced context: files + imports + symbols."
  ;; Add focus file with full content
  (let ((focus-file (che-code-session-focus-file code-session)))
    (when focus-file
      (che-context-code--add-file context focus-file :with-symbols t)))
  ;; Add related files (truncated)
  (dolist (file (che-code-session-context-files code-session))
    (unless (che-context-code--file-in-context-p context file)
      (che-context-code--add-file context file :max-lines 30 :with-outline t)))
  ;; Add import information
  (che-context-code--add-imports context code-session)
  context)

(defun che-context-code--build-comprehensive (context code-session)
  "Build comprehensive context: extensive project information."
  ;; Add focus file
  (let ((focus-file (che-code-session-focus-file code-session)))
    (when focus-file
      (che-context-code--add-file context focus-file :with-symbols t)))
  ;; Add all context files
  (dolist (file (che-code-session-context-files code-session))
    (unless (che-context-code--file-in-context-p context file)
      (che-context-code--add-file context file)))
  ;; Add imports
  (che-context-code--add-imports context code-session)
  ;; Add project structure
  (che-context-code--add-project-structure context code-session)
  context)

;; ------------------------------------------------------------------
;; File Operations
;; ------------------------------------------------------------------

(defun che-context-code--file-in-context-p (context file-path)
  "Check if FILE-PATH is already in CONTEXT."
  (cl-some (lambda (fc)
             (string= (che-code-file-context-path fc) file-path))
           (che-code-context-files context)))

(defun che-context-code--add-file (context file-path &rest options)
  "Add FILE-PATH to CONTEXT with OPTIONS.
OPTIONS:
  :max-lines - Maximum lines to read
  :with-symbols - Include symbol information
  :with-outline - Include file outline only"
  (let* ((max-lines (plist-get options :max-lines))
         (with-symbols (plist-get options :with-symbols))
         (with-outline (plist-get options :with-outline))
         (language (che-context-code--detect-language file-path))
         content)
    (when (and (file-exists-p file-path)
               (< (file-attribute-size (file-attributes file-path))
                  che-context-code-max-file-size))
      ;; Read content
      (setq content (che-context-code--read-file-content
                     file-path max-lines with-outline))
      (when content
        (let* ((tokens (che-context-code--estimate-tokens content))
               (file-ctx (make-che-code-file-context
                          :path file-path
                          :language language
                          :content content
                          :line-range (when max-lines (cons 1 max-lines))
                          :symbols (when with-symbols
                                     (che-context-code--extract-symbols
                                      file-path language))
                          :size (length content)
                          :tokens tokens)))
          (push file-ctx (che-code-context-files context))
          (cl-incf (che-code-context-total-tokens context) tokens))))
  context))

(defun che-context-code--read-file-content (file-path &optional max-lines outline-only)
  "Read content of FILE-PATH.
If MAX-LINES is set, read only that many lines.
If OUTLINE-ONLY is t, extract only function/class signatures."
  (with-temp-buffer
    (condition-case nil
        (progn
          (insert-file-contents file-path)
          (when max-lines
            (goto-line (1+ max-lines))
            (delete-region (point) (point-max)))
          (when outline-only
            (che-context-code--extract-outline (current-buffer)))
          (buffer-string))
      (error nil))))

(defun che-context-code--extract-outline (buffer)
  "Extract function/class signatures from BUFFER."
  ;; This is a simplified version
  ;; Language-specific extraction would be better
  (with-current-buffer buffer
    (let ((outline-lines '()))
      (goto-char (point-min))
      ;; Simple pattern matching for common languages
      (while (re-search-forward "^[[:space:]]*\\(def\\|class\\|function\\)\\s-+\\([^(]+\\)" nil t))
        (push (buffer-substring-no-properties
               (line-beginning-position)
               (line-end-position))
              outline-lines))
      (when outline-lines
        (goto-char (point-max))
        (insert "\n\n;; Outline:\n")
        (dolist (line (nreverse outline-lines))
          (insert ";; " line "\n")))))

(defun che-context-code--extract-symbols (file-path language)
  "Extract symbols from FILE-PATH based on LANGUAGE."
  ;; Placeholder - would use language-specific parsing
  (with-temp-buffer
    (insert-file-contents file-path)
    (let (symbols)
      (goto-char (point-min))
      (while (re-search-forward "^\\s-*\\(def\\|class\\)\\s-+\\([^(]+\\)" nil t)
        (push (match-string 2) symbols))
      symbols)))

(defun che-context-code--detect-language (file-path)
  "Detect programming language for FILE-PATH."
  (let ((ext (file-name-extension file-path)))
    (pcase ext
      ("py" 'python)
      ("js" 'javascript)
      ("ts" 'typescript)
      ("mts" 'typescript)
      ("cts" 'typescript)
      ("tsx" 'typescript)
      ("el" 'emacs-lisp)
      ("go" 'go)
      ("rs" 'rust)
      ("zig" 'zig)
      ((or "clj" "cljc" "cljs") 'clojure)
      ("rb" 'ruby)
      ("java" 'java)
      ((or "c" "h") 'c)
      ((or "cc" "cpp" "cxx" "hh" "hpp" "hxx") 'cpp)
      ("sql" 'sql)
      (_ nil))))

;; ------------------------------------------------------------------
;; Import Analysis
;; ------------------------------------------------------------------

(defun che-context-code--add-imports (context code-session)
  "Add import information to CONTEXT from CODE-SESSION."
  ;; This is a placeholder implementation
  ;; Would need language-specific import extraction
  (let ((focus-file (che-code-session-focus-file code-session)))
    (when focus-file
      (let ((imports (che-context-code--extract-imports focus-file)))
        (when imports
          (let* ((content (format ";; Imports from %s:\n%s\n"
                                  (file-name-nondirectory focus-file)
                                  (mapconcat #'identity imports "\n")))
                 (tokens (che-context-code--estimate-tokens content))
                 (source (make-che-code-context-source
                          :type 'imports
                          :priority 2
                          :content content
                          :tokens tokens
                          :metadata nil)))
            (push source (che-code-context-sources context))
            (cl-incf (che-code-context-total-tokens context) tokens))))))
  context)

(defun che-context-code--extract-imports (file-path)
  "Extract import statements from FILE-PATH."
  (with-temp-buffer
    (insert-file-contents file-path)
    (let (imports)
      (goto-char (point-min))
      ;; Python imports
      (while (re-search-forward "^\\(import\\|from\\)\\s-+\\([^\n]+\\)" nil t)
        (push (match-string 0) imports))
      ;; JavaScript/TypeScript imports
      (goto-char (point-min))
      (while (re-search-forward "^\\(import\\|require\\|export\\)\\s-*[^\n]*" nil t)
        (unless (member (match-string 0) imports)
          (push (match-string 0) imports)))
      (nreverse imports))))

;; ------------------------------------------------------------------
;; Project Structure
;; ------------------------------------------------------------------

(defun che-context-code--add-project-structure (context code-session)
  "Add project structure to CONTEXT."
  (let* ((root (che-code-session-project-root code-session))
         (structure (che-context-code--get-project-structure root)))
    (when structure
      (let* ((content (format ";; Project Structure:\n%s\n" structure))
             (tokens (che-context-code--estimate-tokens content))
             (source (make-che-code-context-source
                      :type 'project-structure
                      :priority 5
                      :content content
                      :tokens tokens
                      :metadata `((root . ,root)))))
        (push source (che-code-context-sources context))
        (cl-incf (che-code-context-total-tokens context) tokens))))
  context)

(defun che-context-code--get-project-structure (root &optional depth)
  "Get project structure as string, limited to DEPTH levels."
  (let ((depth (or depth 2))
        (result ""))
    (with-temp-buffer
      (cd root)
      ;; Use find to get directory structure
      (call-process "find" nil t nil
                    "." "-maxdepth" (number-to-string depth)
                    "-type" "f"
                    "!" "-path" "./.git/*"
                    "!" "-path" "./node_modules/*"
                    "!" "-path" "./__pycache__/*"
                    "!" "-path" "./.venv/*")
      (setq result (buffer-string)))
    result))

;; ------------------------------------------------------------------
;; Optimization
;; ------------------------------------------------------------------

(defun che-context-code--optimize (context)
  "Optimize CONTEXT to fit within budget."
  (let ((budget (che-code-context-budget context))
        (total (che-code-context-total-tokens context)))
    ;; If over budget, truncate content
    (while (> total budget)
      (let ((file-to-truncate (che-context-code--find-largest-file context)))
        (if file-to-truncate
            (progn
              (che-context-code--truncate-file-context file-to-truncate)
              (setq total (che-context-code--recalculate-tokens context)))
          ;; No more files to truncate, remove lowest priority source
          (if (che-context-code--remove-lowest-priority context)
              (setq total (che-context-code--recalculate-tokens context))
            ;; Nothing left to remove; stop instead of spinning.
            (setq total budget)))))
    ;; Update total
    (setf (che-code-context-total-tokens context) total)))

(defun che-context-code--find-largest-file (context)
  "Find the largest file context that can be truncated."
  (cl-find-if (lambda (fc)
                (and (> (che-code-file-context-tokens fc) 100)
                     (null (che-code-file-context-line-range fc))))
              (che-code-context-files context)))

(defun che-context-code--truncate-file-context (file-ctx)
  "Truncate FILE-CTX to roughly half its token count.

Halves the content by characters: a file becomes truncatable at over 100
tokens, which means over 400 characters, and character-halving always
shrinks that.  The previous line-halving floored at ten lines, so a file
of twenty dense lines (a log of minified JSON, say) came out of
\"truncation\" exactly the same size and the budget loop spun on it
forever."
  (let* ((current (che-code-file-context-content file-ctx))
         (keep (max 200 (/ (length current) 2))))
    (setf (che-code-file-context-content file-ctx)
          (concat (substring current 0 keep) "\n;; ... [truncated] ...\n"))
    (setf (che-code-file-context-tokens file-ctx)
          (che-context-code--estimate-tokens
           (che-code-file-context-content file-ctx)))))

(defun che-context-code--remove-lowest-priority (context)
  "Remove the lowest priority source from CONTEXT; return t when removed."
  (let ((sources (che-code-context-sources context)))
    (when sources
      (let ((lowest (cl-reduce (lambda (a b)
                                (if (> (che-code-context-source-priority a)
                                       (che-code-context-source-priority b))
                                    a b))
                              sources)))
        (setf (che-code-context-sources context)
              (delete lowest sources))
        t))))

(defun che-context-code--recalculate-tokens (context)
  "Recalculate total tokens for CONTEXT."
  (let ((total 0))
    (dolist (fc (che-code-context-files context))
      (cl-incf total (che-code-file-context-tokens fc)))
    (dolist (src (che-code-context-sources context))
      (cl-incf total (che-code-context-source-tokens src)))
    total))

;; ------------------------------------------------------------------
;; Output Formatting
;; ------------------------------------------------------------------

(defun che-context-code-to-string (context)
  "Convert CONTEXT to a string for LLM prompt."
  (with-temp-buffer
    ;; Add strategy info
    (insert (format ";; Context Strategy: %s\n"
                    (che-code-context-strategy context)))
    (insert (format ";; Files: %d, Estimated tokens: %d/%d\n\n"
                    (length (che-code-context-files context))
                    (che-code-context-total-tokens context)
                    (che-code-context-budget context)))
    ;; Add sources
    (dolist (source (sort (che-code-context-sources context)
                          (lambda (a b)
                            (< (che-code-context-source-priority a)
                               (che-code-context-source-priority b)))))
      (insert (che-code-context-source-content source))
      (insert "\n"))
    (when (che-code-context-symbols context)
      (insert ";; Related Symbols\n")
      (dolist (symbol (sort (delete-dups
                             (copy-sequence (che-code-context-symbols context)))
                            #'string<))
        (insert symbol "\n"))
      (insert "\n"))
    ;; Add files
    (dolist (file-ctx (che-code-context-files context))
      (insert (format ";; File: %s (%s)\n"
                      (che-code-file-context-path file-ctx)
                      (or (che-code-file-context-language file-ctx) "unknown")))
      (when (che-code-file-context-symbols file-ctx)
        (insert (format ";; Symbols: %s\n"
                        (mapconcat #'identity
                                   (che-code-file-context-symbols file-ctx)
                                   ", "))))
      (insert "```\n")
      (insert (che-code-file-context-content file-ctx))
      (unless (string-suffix-p "\n" (che-code-file-context-content file-ctx))
        (insert "\n"))
      (insert "```\n\n"))
    (buffer-string)))

;; ------------------------------------------------------------------
;; Utilities
;; ------------------------------------------------------------------

(defun che-context-code-get-file-content (context file-path)
  "Get content of FILE-PATH from CONTEXT."
  (cl-find-if (lambda (fc)
                (string= (che-code-file-context-path fc) file-path))
              (che-code-context-files context)))

(defun che-context-code-add-file (context file-path)
  "Manually add FILE-PATH to CONTEXT."
  (unless (che-context-code--file-in-context-p context file-path)
    (che-context-code--add-file context file-path))
  context)

(defun che-context-code-remove-file (context file-path)
  "Remove FILE-PATH from CONTEXT."
  (setf (che-code-context-files context)
        (cl-remove-if (lambda (fc)
                        (string= (che-code-file-context-path fc) file-path))
                      (che-code-context-files context)))
  (che-context-code--recalculate-tokens context)
  context)

;; ------------------------------------------------------------------
;; Provide
;; ------------------------------------------------------------------

(provide 'che-context-code)
;;; che-context-code.el ends here
