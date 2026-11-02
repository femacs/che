;;; che-eliscript.el --- Dual-language Eliscript + Emacs Lisp runtime bridge -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Bridges che's pure Tier-1 Emacs Lisp modules and `che-eliscript-kernel.eli'
;; with the Eliscript compiler and persistent JavaScript worker runtime.
;;
;; Loading this module never starts a worker process, never compiles artifacts,
;; and never touches the filesystem.  Compilation (`che-eliscript-compile-runtime'),
;; worker lifecycle (`che-eliscript-worker-start' / `che-eliscript-worker-stop'),
;; and transparent function acceleration (`che-eliscript-accelerate-core') are
;; activated explicitly.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)

(define-error 'che-eliscript-error "che Eliscript runtime error")
(define-error 'che-eliscript-unavailable-error
  "Eliscript toolchain or runtime is unavailable" 'che-eliscript-error)
(define-error 'che-eliscript-worker-error
  "che Eliscript worker execution error" 'che-eliscript-error)

(defgroup che-eliscript nil
  "Dual-language Eliscript + Emacs Lisp runtime and acceleration for che."
  :group 'chat
  :prefix "che-eliscript-")

(defcustom che-eliscript-root nil
  "Explicit root directory of the Eliscript checkout, or nil for auto-discovery."
  :type '(choice (const :tag "Auto-discover" nil)
                 directory)
  :group 'che-eliscript)

(defcustom che-eliscript-worker-program "bun"
  "JavaScript runtime executable used to launch the Eliscript worker."
  :type 'string
  :group 'che-eliscript)

(defconst che-eliscript--root-directory
  (file-name-directory
   (directory-file-name
    (file-name-directory
     (directory-file-name
      (file-name-directory (or load-file-name buffer-file-name default-directory))))))
  "Repository root directory of che inferred from `che-eliscript.el'.")

(defconst che-eliscript-tier1-modules
  '("lisp/core/che-i18n.el"
    "lisp/core/che-i18n-zh-cn.el"
    "lisp/core/che-align.el"
    "lisp/core/che-search-query.el"
    "lisp/core/che-session-delta.el"
    "lisp/core/che-session-restore-codec.el"
    "lisp/core/che-session-restore-value.el"
    "lisp/core/che-session-publication-capture.el"
    "lisp/core/che-session-publication-json.el"
    "lisp/core/che-mdp.el"
    "lisp/core/che-markdown.el"
    "lisp/llm/che-model-capabilities.el"
    "lisp/core/che-model-selection.el"
    "lisp/llm/che-model-event.el"
    "lisp/core/che-context-budget.el"
    "lisp/agent/che-agent-budget.el"
    "lisp/agent/che-agent-failure.el"
    "lisp/cli/che-cli.el")
  "Pure Tier-1 Emacs Lisp modules in che shared with the Eliscript runtime.")

(defconst che-eliscript-accelerated-functions
  '(che-align-column-widths
    che-align-row
    che-align-fit-widths
    che-align-truncate
    che-search-query-normalize
    che-search-query-span
    che-session-delta-build
    che-mdp-parse
    che-mdp-encode
    che-mdp-encode-tool-result
    che-mdp-limited-view
    che-markdown-render
    che-i18n-lookup
    che-i18n-resolve-alias
    che-model-capabilities--values-to-wire
    che-model-capabilities--wire-to-values
    che-model-event-normalize-usage
    che-context-budget-usable
    che-agent-budget-remaining
    che-agent-budget-exhausted-p
    che-agent-failure-call-key
    che-cli-parse)
  "Pure Tier-1 functions eligible for transparent Eliscript worker offload.")

(defvar che-eliscript--worker nil
  "Owned persistent `eliscript-worker' instance for che, or nil.")

(defvar che-eliscript--accelerated-originals (make-hash-table :test #'eq)
  "Preserved native Emacs Lisp function definitions for accelerated symbols.")

(defvar che-eliscript--offload-count 0
  "Number of calls executed on the persistent Eliscript worker.")

(defvar che-eliscript--fallback-count 0
  "Number of accelerated calls that fell back to native Emacs Lisp.")

(declare-function eliscript-compile-file "eliscript" (input-file &optional output-file))
(declare-function eliscript-runtime--collect-defined-functions "eliscript-runtime" (source))
(declare-function eliscript-runtime--elisp-module-source "eliscript-runtime"
                  (source function-names module-name))
(declare-function eliscript-runtime--rewrite-external-runtime-imports "eliscript-runtime" (out-mjs))
(declare-function eliscript-worker-start "eliscript-worker" (&optional command))
(declare-function eliscript-worker-stop "eliscript-worker" (worker))
(declare-function eliscript-worker-live-p "eliscript-worker" (worker))
(declare-function eliscript-worker-call-sync "eliscript-worker"
                  (worker module export arguments &rest keys))

;; ------------------------------------------------------------------
;; Toolchain Discovery & Loading
;; ------------------------------------------------------------------

(defun che-eliscript--valid-root-p (directory)
  "Return non-nil when DIRECTORY is a complete Eliscript checkout."
  (and (stringp directory)
       (not (string-empty-p directory))
       (file-directory-p directory)
       (file-regular-p (expand-file-name "compiler/eliscript.el" directory))
       (file-regular-p (expand-file-name "editor/eliscript-runtime.el" directory))
       (file-regular-p (expand-file-name "tools/worker/eliscript-worker.el" directory))
       (or (file-regular-p (expand-file-name "dist/runtime/lisp.mjs" directory))
           (file-regular-p (expand-file-name "runtime/lisp.eli" directory)))))

(defun che-eliscript-find-root ()
  "Locate the Eliscript root directory without hardcoded absolute paths."
  (let* ((env-root (getenv "CHE_ELISCRIPT_ROOT"))
         (located-compiler (locate-library "eliscript"))
         (located-root (and located-compiler
                            (file-name-directory
                             (directory-file-name
                              (file-name-directory located-compiler)))))
         (candidates
          (delq nil
                (list che-eliscript-root
                      (and env-root (not (string-empty-p env-root)) env-root)
                      located-root
                      (expand-file-name "../../eliscript" che-eliscript--root-directory)
                      (expand-file-name "../eliscript" che-eliscript--root-directory)))))
    (seq-some (lambda (candidate)
                (let ((expanded (file-name-as-directory (expand-file-name candidate))))
                  (and (che-eliscript--valid-root-p expanded) expanded)))
              candidates)))

(defun che-eliscript-available-p ()
  "Return non-nil when both the Eliscript toolchain and JS runtime are available."
  (and (che-eliscript-find-root)
       (executable-find che-eliscript-worker-program)
       t))

(defun che-eliscript-load-libraries ()
  "Add Eliscript compiler/editor/worker directories to `load-path' and load them."
  (let ((root (che-eliscript-find-root)))
    (unless root
      (signal 'che-eliscript-unavailable-error
              '("Cannot locate Eliscript checkout (set `che-eliscript-root' or `CHE_ELISCRIPT_ROOT')")))
    (dolist (subdir '("compiler" "editor" "tools/worker"))
      (add-to-list 'load-path (expand-file-name subdir root)))
    (require 'eliscript)
    (require 'eliscript-runtime)
    (require 'eliscript-worker)
    root))

;; ------------------------------------------------------------------
;; Kernel Paths, Digests & Atomic Bundle Compilation
;; ------------------------------------------------------------------

(defun che-eliscript-kernel-source-file (&optional che-root)
  "Return the absolute path to `lisp/core/che-eliscript-kernel.eli'."
  (expand-file-name "lisp/core/che-eliscript-kernel.eli"
                    (or che-root che-eliscript--root-directory)))

(defun che-eliscript-kernel-bundle-file (&optional che-root)
  "Return the absolute path to the compiled `lisp/core/che-eliscript-kernel.mjs'."
  (expand-file-name "lisp/core/che-eliscript-kernel.mjs"
                    (or che-root che-eliscript--root-directory)))

(defun che-eliscript--file-sha256 (file)
  "Return the SHA-256 hex digest of FILE's exact bytes."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(defun che-eliscript-source-files (&optional che-root)
  "Return the ordered list of source files comprising the dual-host kernel."
  (let ((root (or che-root che-eliscript--root-directory)))
    (cons (che-eliscript-kernel-source-file root)
          (mapcar (lambda (rel) (expand-file-name rel root))
                  che-eliscript-tier1-modules))))

(defun che-eliscript-sources-digest (&optional che-root)
  "Return one combined SHA-256 digest over `che-eliscript-kernel.eli' and Tier-1 `.el' files."
  (let ((files (che-eliscript-source-files che-root)))
    (secure-hash
     'sha256
     (mapconcat (lambda (file)
                  (concat (file-relative-name file (or che-root che-eliscript--root-directory))
                          ":"
                          (che-eliscript--file-sha256 file)
                          "\n"))
                files
                ""))))

(defun che-eliscript--stage-kernel-source (che-root)
  "Compile `che-eliscript-kernel.eli' and Tier-1 `.el' modules into a staged `.eli' module for CHE-ROOT."
  (let* ((sources (che-eliscript-source-files che-root))
         (combined-elisp
          (mapconcat (lambda (file)
                       (with-temp-buffer
                         (insert-file-contents file)
                         (buffer-string)))
                     sources
                     "\n"))
         (defined-fns (eliscript-runtime--collect-defined-functions combined-elisp))
         (module-literals
          (mapconcat (lambda (rel) (concat " " (json-encode-string rel)))
                     che-eliscript-tier1-modules
                     ""))
         (compiled (eliscript-runtime--elisp-module-source
                    combined-elisp
                    defined-fns
                    "che.core.eliscript-kernel"))
         (extra-defs
          (concat
           "  (defconst elisp-module-names (js-array" module-literals "))\n"
           "  (defun loadElispSource (source &optional filename)\n"
           "    (evalSession (ensureDefaultSession) source filename)\n"
           "    t)\n"
           "  (defun verifyRepositoryModules (entries)\n"
           "    (let ((verify-session (createSession))\n"
           "          (loaded 0)\n"
           "          (failures (js-array)))\n"
           "      (js-call entries :forEach\n"
           "               (lambda (item)\n"
           "                 (registerModule verify-session\n"
           "                                 (aref item 0)\n"
           "                                 (aref item 2)\n"
           "                                 (aref item 1))))\n"
           "      (js-call entries :forEach\n"
           "               (lambda (item)\n"
           "                 (try\n"
           "                   (progn\n"
           "                     (evalSession verify-session (aref item 2) (aref item 1))\n"
           "                     (setq loaded (+ loaded 1)))\n"
           "                   (catch err\n"
           "                     (js-call failures :push\n"
           "                              (js-object :feature (aref item 0)\n"
           "                                         :file (aref item 1)\n"
           "                                         :error (get err :message)))))))\n"
           "      (js-object :total (js-length entries)\n"
           "                 :loaded loaded\n"
           "                 :failed (js-length failures)\n"
           "                 :failures failures)))\n"
           "  (defun elispModules ()\n"
           "    (js-call elisp-module-names :slice))\n"
           "  (defun kernelStatus ()\n"
           "    (js-object :status \"ok\"\n"
           "               :host \"eliscript\"\n"
           "               :moduleCount (js-length elisp-module-names)\n"
           "               :functionCount (js-length exported-function-names)\n"
           "               :modules (js-call elisp-module-names :slice)))\n")))
    (replace-regexp-in-string
     "  (export loadWithSession ensureDefaultSession getDefaultSession getLoaded callSessionFn evalSessionFn invokeSessionFn exportedFunctions callElisp evalElisp invokeElisp elispFunctions))\n\\'"
     (concat extra-defs
             "  (export loadWithSession ensureDefaultSession getDefaultSession getLoaded callSessionFn evalSessionFn invokeSessionFn exportedFunctions callElisp evalElisp invokeElisp elispFunctions loadElispSource verifyRepositoryModules elispModules kernelStatus))\n")
     compiled t t)))

(defun che-eliscript-bundle-up-to-date-p (&optional che-root)
  "Return non-nil when `che-eliscript-kernel.mjs' exists and matches current sources."
  (let* ((root (or che-root che-eliscript--root-directory))
         (bundle (che-eliscript-kernel-bundle-file root))
         (stamp-file (concat bundle ".sha256")))
    (and (file-regular-p bundle)
         (file-regular-p stamp-file)
         (let ((recorded (string-trim
                          (with-temp-buffer
                            (insert-file-contents stamp-file)
                            (buffer-string)))))
           (equal recorded (che-eliscript-sources-digest root))))))

(defun che-eliscript-compile-runtime (&optional force che-root)
  "Atomically compile `che-eliscript-kernel.eli' and Tier-1 `.el' modules into `.mjs'.
When FORCE is nil and the bundle matches `che-eliscript-sources-digest', reuse it.
Verifies SHA-256 stability of all source files across compilation."
  (let* ((root (or che-root che-eliscript--root-directory))
         (_eliscript-root (che-eliscript-load-libraries))
         (bundle (che-eliscript-kernel-bundle-file root))
         (stamp-file (concat bundle ".sha256")))
    (if (and (not force) (che-eliscript-bundle-up-to-date-p root))
        bundle
      (let* ((sources (che-eliscript-source-files root))
             (hashes-before (mapcar #'che-eliscript--file-sha256 sources))
             (digest-before (che-eliscript-sources-digest root))
             (stage-dir (make-temp-file "che-eliscript-build-" t))
             (staged-eli (expand-file-name "che-eliscript-kernel.eli" stage-dir))
             (staged-mjs (expand-file-name "che-eliscript-kernel.mjs" stage-dir))
             (staged-map (concat staged-mjs ".map")))
        (unwind-protect
            (progn
              (let ((coding-system-for-write 'utf-8-unix))
                (with-temp-file staged-eli
                  (insert (che-eliscript--stage-kernel-source root))))
              (eliscript-compile-file staged-eli staged-mjs)
              (unless (file-regular-p staged-mjs)
                (signal 'che-eliscript-error
                        (list "Eliscript kernel compilation produced no .mjs artifact")))
              (unless (and (equal hashes-before
                                  (mapcar #'che-eliscript--file-sha256 sources))
                           (equal digest-before
                                  (che-eliscript-sources-digest root)))
                (signal 'che-eliscript-error
                        (list "Source files changed during Eliscript compilation; nothing installed")))
              (rename-file staged-mjs bundle t)
              (eliscript-runtime--rewrite-external-runtime-imports bundle)
              (when (file-regular-p staged-map)
                (rename-file staged-map (concat bundle ".map") t))
              (let ((coding-system-for-write 'utf-8-unix))
                (with-temp-file stamp-file
                  (insert digest-before "\n")))
              bundle)
          (when (file-directory-p stage-dir)
            (delete-directory stage-dir t)))))))

;; ------------------------------------------------------------------
;; Owned Persistent Worker Lifecycle
;; ------------------------------------------------------------------

(defun che-eliscript-worker-live-p ()
  "Return non-nil when che's owned Eliscript worker process is live."
  (and che-eliscript--worker
       (fboundp 'eliscript-worker-live-p)
       (eliscript-worker-live-p che-eliscript--worker)
       t))

(defun che-eliscript-worker-stop ()
  "Stop che's owned persistent Eliscript worker if running."
  (interactive)
  (when che-eliscript--worker
    (let ((worker che-eliscript--worker))
      (setq che-eliscript--worker nil)
      (when (fboundp 'eliscript-worker-stop)
        (ignore-errors (eliscript-worker-stop worker)))))
  nil)

(defun che-eliscript-worker-start (&optional force-recompile)
  "Start or reuse che's owned persistent Eliscript worker.
Compiles `che-eliscript-kernel.mjs' first when missing or when FORCE-RECOMPILE
is non-nil."
  (interactive "P")
  (unless (che-eliscript-available-p)
    (signal 'che-eliscript-unavailable-error
            '("Eliscript runtime or worker program is unavailable")))
  (che-eliscript-load-libraries)
  (che-eliscript-compile-runtime force-recompile)
  (unless (che-eliscript-worker-live-p)
    (setq che-eliscript--worker (eliscript-worker-start))
    (add-hook 'kill-emacs-hook #'che-eliscript-worker-stop))
  che-eliscript--worker)

(defun che-eliscript-worker-ensure ()
  "Return che's live Eliscript worker, starting it if needed."
  (if (che-eliscript-worker-live-p)
      che-eliscript--worker
    (che-eliscript-worker-start)))

;; ------------------------------------------------------------------
;; Dual-Host Execution & Batch Pipeline Entry Points
;; ------------------------------------------------------------------

(defun che-eliscript--serialize-args (args)
  "Serialize ARGS as an unambiguous Elisp list string for `callElisp'."
  (let ((print-length nil)
        (print-level nil)
        (print-circle nil)
        (print-escape-newlines nil))
    (prin1-to-string args)))

(defun che-eliscript--native-function (fn-sym)
  "Return the original native Emacs Lisp function for FN-SYM."
  (or (gethash fn-sym che-eliscript--accelerated-originals)
      (symbol-function fn-sym)))

(defun che-eliscript-call-worker (fn-sym &rest args)
  "Invoke FN-SYM with ARGS strictly on the live che Eliscript worker.
Signals `che-eliscript-worker-error' if the worker is not running or fails."
  (unless (che-eliscript-worker-live-p)
    (signal 'che-eliscript-worker-error
            (list (format "Eliscript worker is not running for %s" fn-sym))))
  (condition-case err
      (let* ((bundle (che-eliscript-kernel-bundle-file))
             (sexp (che-eliscript--serialize-args args))
             (reply (eliscript-worker-call-sync
                     che-eliscript--worker
                     bundle
                     "callElisp"
                     (list (symbol-name fn-sym) sexp))))
        (unless (stringp reply)
          (signal 'che-eliscript-worker-error
                  (list (format "Non-string reply from Eliscript worker for %s" fn-sym))))
        (cl-incf che-eliscript--offload-count)
        (car (read-from-string reply)))
    (che-eliscript-worker-error
     (signal (car err) (cdr err)))
    (error
     (signal 'che-eliscript-worker-error
             (list (format "Worker call %s failed: %s"
                           fn-sym (error-message-string err)))))))

(defun che-eliscript-call (fn-sym &rest args)
  "Invoke FN-SYM with ARGS on the Eliscript worker when live, else native Elisp."
  (if (che-eliscript-worker-live-p)
      (condition-case nil
          (apply #'che-eliscript-call-worker fn-sym args)
        (error
         (cl-incf che-eliscript--fallback-count)
         (apply (che-eliscript--native-function fn-sym) args)))
    (cl-incf che-eliscript--fallback-count)
    (apply (che-eliscript--native-function fn-sym) args)))

(defun che-eliscript-eval (program)
  "Evaluate Elisp S-expression string PROGRAM inside the Eliscript worker session."
  (unless (stringp program)
    (signal 'wrong-type-argument (list 'stringp program)))
  (unless (che-eliscript-worker-live-p)
    (signal 'che-eliscript-worker-error
            (list "Eliscript worker is not running for `che-eliscript-eval'")))
  (condition-case err
      (let* ((bundle (che-eliscript-kernel-bundle-file))
             (reply (eliscript-worker-call-sync
                     che-eliscript--worker
                     bundle
                     "evalElisp"
                     (list program))))
        (unless (stringp reply)
          (signal 'che-eliscript-worker-error
                  (list "Non-string reply from Eliscript worker `evalElisp'")))
        (cl-incf che-eliscript--offload-count)
        (car (read-from-string reply)))
    (che-eliscript-worker-error
     (signal (car err) (cdr err)))
    (error
     (signal 'che-eliscript-worker-error
             (list (format "Worker eval failed: %s"
                           (error-message-string err)))))))

(defun che-eliscript-verify-repository-modules (&optional che-root)
  "Load all non-worker `.el' modules of CHE-ROOT inside the Eliscript worker.
Returns a plist `(:total INT :loaded INT :failed INT :failures LIST)'."
  (unless (che-eliscript-worker-live-p)
    (signal 'che-eliscript-worker-error
            (list "Eliscript worker is not running for `che-eliscript-verify-repository-modules'")))
  (let* ((root (or che-root che-eliscript--root-directory))
         (lisp-dir (expand-file-name "lisp" root))
         (files (seq-filter
                 (lambda (file)
                   (not (string-suffix-p "-worker.el" file)))
                 (directory-files-recursively lisp-dir "\\.el\\'")))
         (entries
          (mapcar (lambda (file)
                    (vector (file-name-base file)
                            file
                            (with-temp-buffer
                              (insert-file-contents file)
                              (buffer-string))))
                  files))
         (reply (eliscript-worker-call-sync
                 che-eliscript--worker
                 (che-eliscript-kernel-bundle-file root)
                 "verifyRepositoryModules"
                 (list (vconcat entries)))))
    (list :total (alist-get 'total reply)
          :loaded (alist-get 'loaded reply)
          :failed (alist-get 'failed reply)
          :failures (alist-get 'failures reply))))

(defun che-eliscript-kernel--publication-encode (records)
  "Native implementation of one-pass publication JSONL encoding for RECORDS."
  (require 'che-session-publication-capture)
  (require 'che-session-publication-json)
  (let* ((captured
          (mapcar (lambda (rec)
                    (let ((cap (che-session-publication-capture-create-value rec)))
                      (while (not (che-session-publication-capture-step cap 64 1.0)))
                      (che-session-publication-capture-snapshot cap)))
                  records))
         (enc (che-session-publication-json-create-records-encoder captured))
         (chunks nil))
    (while (eq (che-session-publication-json-outcome enc) 'pending)
      (che-session-publication-json-step enc 64 1.0)
      (when-let* ((chunk (che-session-publication-json-take-chunk enc)))
        (push chunk chunks)))
    (unless (eq (che-session-publication-json-outcome enc) 'encoded)
      (error "Native publication JSONL encoding failed: %S"
             (che-session-publication-json-outcome enc)))
    (decode-coding-string (apply #'concat (nreverse chunks)) 'utf-8-unix)))

(defun che-eliscript-publication-encode-records (records)
  "Capture and encode RECORDS into exact UTF-8 JSONL string.
Runs in one continuous pass on the Eliscript worker when live, or falls back to
native Emacs Lisp capture and chunked JSON encoding."
  (che-eliscript-call 'che-eliscript-kernel--publication-encode records))

(defun che-eliscript-kernel--publication-verify (records expected-utf8)
  "Native implementation of one-pass publication verification for RECORDS."
  (require 'che-session-publication-capture)
  (require 'che-session-publication-json)
  (let* ((raw-bytes (encode-coding-string expected-utf8 'utf-8-unix))
         (caps (mapcar (lambda (rec)
                         (let ((cap (che-session-publication-capture-create-value rec)))
                           (while (not (che-session-publication-capture-step cap 64 1.0)))
                           cap))
                       records))
         (snaps (mapcar #'che-session-publication-capture-snapshot caps))
         (cmp (che-session-publication-json-create-records snaps raw-bytes)))
    (while (eq (che-session-publication-json-outcome cmp) 'pending)
      (che-session-publication-json-step cmp 64 1.0))
    (let ((matches t)
          (idx 0))
      (dolist (cap caps)
        (unless (che-session-publication-capture-matches-value-p cap (nth idx records))
          (setq matches nil))
        (setq idx (1+ idx)))
      (list :outcome (che-session-publication-json-outcome cmp)
            :matches-source matches
            :offset (che-session-publication-json-offset cmp)))))

(defun che-eliscript-publication-verify-records (records expected-utf8)
  "Capture RECORDS and verify against EXPECTED-UTF8 JSONL text.
Returns a plist `(:outcome OUTCOME :matches-source BOOL :offset INT)'."
  (che-eliscript-call 'che-eliscript-kernel--publication-verify records expected-utf8))

(defun che-eliscript-kernel--restore-roundtrip (records-alist-list)
  "Native implementation of restoration packet-chain verification for RECORDS-ALIST-LIST."
  (require 'che-session-restore-codec)
  (require 'che-session-restore-value)
  (let* ((tables
          (mapcar (lambda (alist)
                    (let ((ht (make-hash-table :test 'equal)))
                      (dolist (pair alist)
                        (puthash (if (symbolp (car pair))
                                     (symbol-name (car pair))
                                   (car pair))
                                 (cdr pair)
                                 ht))
                      ht))
                  records-alist-list))
         (encoded (che-session-restore-codec-encode tables))
         (packets (plist-get encoded :packets))
         (codec (che-session-restore-codec-create))
         (raw-records nil))
    (dolist (pkt packets)
      (setq raw-records
            (append raw-records (che-session-restore-codec-feed codec pkt))))
    (let ((materialized
           (mapcar (lambda (raw-root)
                     (let ((vstate (che-session-restore-value-create codec raw-root)))
                       (while (not (che-session-restore-value-step vstate 64 1.0)))
                       (che-session-restore-value-take vstate)))
                   raw-records))
          (finished (che-session-restore-codec-finish
                     codec
                     (plist-get encoded :bytes)
                     (plist-get encoded :packet-count)
                     (plist-get encoded :records)
                     (plist-get encoded :chain))))
      (list :verified (and finished t)
            :records (plist-get encoded :records)
            :bytes (plist-get encoded :bytes)
            :packet-count (plist-get encoded :packet-count)
            :chain (plist-get encoded :chain)
            :values materialized))))

(defun che-eliscript-restore-roundtrip-check (records-alist-list)
  "Encode, packet-feed, SHA-256-verify, and materialize RECORDS-ALIST-LIST."
  (che-eliscript-call 'che-eliscript-kernel--restore-roundtrip records-alist-list))

;; ------------------------------------------------------------------
;; Transparent Core Acceleration & Telemetry
;; ------------------------------------------------------------------

(defun che-eliscript-accelerated-p (&optional fn-sym)
  "Return non-nil when FN-SYM (or any core function if nil) is accelerated."
  (if fn-sym
      (and (gethash fn-sym che-eliscript--accelerated-originals) t)
    (> (hash-table-count che-eliscript--accelerated-originals) 0)))

(defun che-eliscript-accelerate-function (fn-sym &optional predicate)
  "Install transparent Eliscript worker offload on FN-SYM with native fallback.
When PREDICATE is non-nil, only calls satisfying (apply PREDICATE args) offload."
  (unless (fboundp fn-sym)
    (signal 'void-function (list fn-sym)))
  (let ((orig (che-eliscript--native-function fn-sym)))
    (puthash fn-sym orig che-eliscript--accelerated-originals)
    (fset fn-sym
          (lambda (&rest args)
            (if (and (che-eliscript-worker-live-p)
                     (or (null predicate) (apply predicate args)))
                (apply #'che-eliscript-call fn-sym args)
              (cl-incf che-eliscript--fallback-count)
              (apply orig args))))
    fn-sym))

(defun che-eliscript-accelerate-core (&optional predicate)
  "Install transparent Eliscript worker acceleration across `che-eliscript-accelerated-functions'."
  (interactive)
  (dolist (fn-sym che-eliscript-accelerated-functions)
    (when (fboundp fn-sym)
      (che-eliscript-accelerate-function fn-sym predicate)))
  che-eliscript-accelerated-functions)

(defun che-eliscript-deaccelerate-core ()
  "Restore native Emacs Lisp definitions for all accelerated functions."
  (interactive)
  (let (restored)
    (maphash (lambda (fn-sym orig)
               (when (symbolp fn-sym)
                 (fset fn-sym orig)
                 (push fn-sym restored)))
             che-eliscript--accelerated-originals)
    (clrhash che-eliscript--accelerated-originals)
    (nreverse restored)))

(defun che-eliscript-reset-counters ()
  "Reset worker offload and native fallback telemetry counters to zero."
  (setq che-eliscript--offload-count 0
        che-eliscript--fallback-count 0))

(defun che-eliscript-worker-status ()
  "Return a diagnostic status plist for che's Eliscript runtime bridge."
  (list :available (che-eliscript-available-p)
        :eliscript-root (che-eliscript-find-root)
        :kernel-source (che-eliscript-kernel-source-file)
        :kernel-bundle (che-eliscript-kernel-bundle-file)
        :bundle-up-to-date (che-eliscript-bundle-up-to-date-p)
        :worker-live (che-eliscript-worker-live-p)
        :accelerated (che-eliscript-accelerated-p)
        :accelerated-count (hash-table-count che-eliscript--accelerated-originals)
        :tier1-modules (copy-sequence che-eliscript-tier1-modules)
        :offload-count che-eliscript--offload-count
        :fallback-count che-eliscript--fallback-count))

;;;###autoload
(defun che-eliscript-status ()
  "Display the current status of che's Eliscript + Emacs Lisp runtime."
  (interactive)
  (let ((status (che-eliscript-worker-status)))
    (message "che-eliscript: available=%s worker-live=%s bundle-up-to-date=%s accelerated=%d offloaded=%d fallbacks=%d"
             (plist-get status :available)
             (plist-get status :worker-live)
             (plist-get status :bundle-up-to-date)
             (plist-get status :accelerated-count)
             (plist-get status :offload-count)
             (plist-get status :fallback-count))
    status))

(provide 'che-eliscript)
;;; che-eliscript.el ends here
