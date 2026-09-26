;;; che-plugin.el --- Scoped Emacs plugin host -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; A small plugin kernel for che.  The agent loop remains the only
;; concrete driver; surrounding capabilities are added through named
;; extension points.  Emacs already has features, hooks, and
;; unwind-protect; this module gives those a scoped service context:
;;
;;   (che-plugin-define 'emacs
;;     :inject '(che-tool-forge)
;;     :setup (lambda (ctx) ...)
;;     :teardown (lambda (ctx) ...))
;;
;; Plugins must not be eval'd from disk unless listed in
;; `che-plugin-enabled'.  User files under ~/.che/plugins/ are only
;; loaded when `che-plugin-load-user-directory' is non-nil.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'che-log)
(require 'che-runtime-hook)
(require 'che-tool-forge)

(defgroup che-plugin nil
  "Plugin host for che."
  :group 'chat
  :prefix "che-plugin-")

(defcustom che-plugin-enabled '(emacs)
  "Built-in plugin names started with `che-plugin-start-enabled'."
  :type '(repeat symbol)
  :group 'che-plugin)

(defcustom che-plugin-directory
  (expand-file-name "~/.che/plugins/")
  "Directory of optional user plugins."
  :type 'directory
  :group 'che-plugin)

(defcustom che-plugin-load-user-directory nil
  "When non-nil, load `*.el' files from `che-plugin-directory'.
Disabled by default because those files run as Lisp."
  :type 'boolean
  :group 'che-plugin)

(cl-defstruct (che-plugin
               (:constructor che-plugin-create)
               (:copier nil))
  name
  description
  inject
  setup
  teardown
  (active nil)
  (state 'pending)
  error
  owner
  owned-tools
  owned-services
  owned-hooks
  owned-resources)

(defvar che-plugin--registry (make-hash-table :test 'eq)
  "Registered plugins keyed by name.")

(defvar che-plugin--services (make-hash-table :test 'eq)
  "Named services provided by the running plugin context.")

(defvar che-plugin--started nil
  "Plugin names started in this Emacs session.")

(defvar che-plugin--current-owner nil
  "Plugin currently running setup or teardown.")

(defvar che-plugin--retrying nil
  "Non-nil while pending plugin dependencies are being retried.")

(defvar che-plugin-before-tool-call-functions nil
  "Hook: (run call) -> nil or (:block t :reason STRING).")
(defvar che-plugin-after-tool-call-functions nil
  "Hook: (run call result).")
(defvar che-plugin-pre-step-functions nil
  "Hook: (run) before each LLM turn.")
(defvar che-plugin-post-turn-functions nil
  "Hook: (run processed) after each turn.")

(defun che-plugin-define (name &rest spec)
  "Register plugin NAME from SPEC keys :description :inject :setup :teardown."
  (puthash name
           (che-plugin-create
            :name name
            :description (plist-get spec :description)
            :inject (plist-get spec :inject)
            :setup (plist-get spec :setup)
            :teardown (plist-get spec :teardown)
            :owner name
            :active nil)
           che-plugin--registry)
  name)

(defun che-plugin-get (name)
  "Return the registered plugin named NAME, or nil."
  (gethash name che-plugin--registry))

(defun che-plugin-list ()
  "Return registered plugin names."
  (let (names)
    (maphash (lambda (name _plugin) (push name names))
             che-plugin--registry)
    (sort names (lambda (a b)
                  (string< (symbol-name a) (symbol-name b))))))

(defun che-plugin-provide (service value)
  "Provide SERVICE with VALUE in the plugin context."
  (when-let ((plugin (and che-plugin--current-owner
                          (che-plugin-get che-plugin--current-owner))))
    (let ((missing (make-symbol "missing-service")))
      (push (list :type 'service
                  :id service
                  :previous (gethash service che-plugin--services missing)
                  :missing missing)
            (che-plugin-owned-resources plugin)))
    (push service (che-plugin-owned-services plugin)))
  (puthash service value che-plugin--services)
  (unless che-plugin--current-owner
    (che-plugin-retry-pending))
  value)

(defun che-plugin-service (name)
  "Return the service named NAME, or nil."
  (gethash name che-plugin--services))

(defun che-plugin-context ()
  "Return a snapshot alist of current plugin services."
  (let (items)
    (maphash (lambda (key value) (push (cons key value) items))
             che-plugin--services)
    items))

(defun che-plugin--inject-ready-p (plugin)
  "Return non-nil when PLUGIN inject requirements are satisfied."
  (cl-every (lambda (name)
              (or (che-plugin-service name)
                  (featurep name)))
            (or (che-plugin-inject plugin) nil)))

(defun che-plugin--record-tool (plugin tool-id)
  "Record TOOL-ID as owned by PLUGIN."
  (cl-pushnew tool-id (che-plugin-owned-tools plugin)))

(defun che-plugin-register-tool (tool)
  "Register TOOL and mark it as owned by the current plugin when any."
  (when che-plugin--current-owner
    (setf (che-forged-tool-owner tool) che-plugin--current-owner))
  (let* ((previous (che-tool-forge-get (che-forged-tool-id tool)))
         (registered (che-tool-forge-register tool)))
    (when-let ((plugin (and che-plugin--current-owner
                            (che-plugin-get che-plugin--current-owner))))
      (che-plugin--record-tool plugin (che-forged-tool-id registered))
      (push (list :type 'tool
                  :id (che-forged-tool-id registered)
                  :previous previous)
            (che-plugin-owned-resources plugin)))
    registered))

(defun che-plugin-add-hook (hook function)
  "Add FUNCTION to HOOK and record ownership for rollback."
  (let ((already-present (and (boundp hook)
                              (member function (symbol-value hook)))))
    (add-hook hook function)
    (when-let ((plugin (and che-plugin--current-owner
                            (che-plugin-get che-plugin--current-owner))))
      (unless already-present
        (push (cons hook function) (che-plugin-owned-hooks plugin))
        (push (list :type 'hook :hook hook :function function)
              (che-plugin-owned-resources plugin))))
    function))

(defun che-plugin-register-runtime-hook (declaration)
  "Register runtime hook DECLARATION with plugin ownership and rollback."
  (unless (che-runtime-hook-p declaration)
    (error "Not a runtime hook declaration: %S" declaration))
  (when (and che-plugin--current-owner
             (null (che-runtime-hook-owner declaration)))
    (setf (che-runtime-hook-owner declaration) che-plugin--current-owner))
  (let* ((id (che-runtime-hook-id declaration))
         (previous (che-runtime-hook-get id))
         (registered (che-runtime-hook-register declaration)))
    (when-let* ((plugin (and che-plugin--current-owner
                             (che-plugin-get che-plugin--current-owner))))
      (push (list :type 'runtime-hook :id id :previous previous)
            (che-plugin-owned-resources plugin)))
    registered))

(defun che-plugin--rollback-resource (resource)
  "Rollback one owned RESOURCE."
  (pcase (plist-get resource :type)
    ('runtime-hook
     (if-let* ((previous (plist-get resource :previous)))
         (che-runtime-hook-register previous)
       (che-runtime-hook-unregister (plist-get resource :id))))
    ('hook
     (remove-hook (plist-get resource :hook)
                  (plist-get resource :function)))
    ('tool
     (if-let ((previous (plist-get resource :previous)))
         (puthash (plist-get resource :id)
                  previous
                  che-tool-forge--registry)
       (che-tool-forge-unload (plist-get resource :id))))
    ('service
     (let ((previous (plist-get resource :previous))
           (missing (plist-get resource :missing))
           (id (plist-get resource :id)))
       (if (eq previous missing)
           (remhash id che-plugin--services)
         (puthash id previous che-plugin--services))))))

(defun che-plugin--rollback-owned (plugin)
  "Rollback owned resources for PLUGIN in reverse registration order."
  (dolist (resource (che-plugin-owned-resources plugin))
    (condition-case err
        (che-plugin--rollback-resource resource)
      (error
       (che-log "[plugin] rollback failed for %S: %s"
                 resource (error-message-string err)))))
  (setf (che-plugin-owned-resources plugin) nil
        (che-plugin-owned-hooks plugin) nil
        (che-plugin-owned-tools plugin) nil
        (che-plugin-owned-services plugin) nil))

(defun che-plugin-start (name)
  "Start plugin NAME.  Return the plugin or nil."
  (let ((plugin (che-plugin-get name)))
    (cond
     ((null plugin)
      (che-log "[plugin] unknown plugin %s" name)
      nil)
     ((che-plugin-active plugin)
      plugin)
     ((not (che-plugin--inject-ready-p plugin))
      (che-log "[plugin] %s waiting for inject %S"
                name (che-plugin-inject plugin))
      (setf (che-plugin-state plugin) 'pending)
      nil)
     (t
      (condition-case err
          (let ((che-plugin--current-owner name))
            (when (functionp (che-plugin-setup plugin))
              (funcall (che-plugin-setup plugin) (che-plugin-context)))
            (setf (che-plugin-active plugin) t
                  (che-plugin-state plugin) 'active
                  (che-plugin-error plugin) nil)
            (cl-pushnew name che-plugin--started)
            (unless che-plugin--retrying
              (che-plugin-retry-pending))
            plugin)
        (error
         (che-plugin--rollback-owned plugin)
         (setf (che-plugin-active plugin) nil
               (che-plugin-state plugin) 'failed
               (che-plugin-error plugin) (error-message-string err))
         (che-log "[plugin] failed to start %s: %s"
                   name (error-message-string err))
         nil))))))

(defun che-plugin-stop (name)
  "Stop plugin NAME if it is active."
  (when-let ((plugin (che-plugin-get name)))
    (when (che-plugin-active plugin)
      (let ((che-plugin--current-owner name)
            teardown-error)
        (unwind-protect
            (condition-case err
                (when (functionp (che-plugin-teardown plugin))
                  (funcall (che-plugin-teardown plugin)
                           (che-plugin-context)))
              (error
               (setq teardown-error (error-message-string err))
               (che-log "[plugin] teardown failed for %s: %s"
                         name teardown-error)))
          (che-plugin--rollback-owned plugin))
        (setf (che-plugin-error plugin) teardown-error))
      (setf (che-plugin-active plugin) nil
            (che-plugin-state plugin) 'disposed)
      (setq che-plugin--started (delq name che-plugin--started)))
    plugin))

(defun che-plugin-retry-pending ()
  "Retry plugins that are pending and explicitly enabled."
  (let ((che-plugin--retrying t))
    (maphash
     (lambda (name plugin)
       (when (and (eq (che-plugin-state plugin) 'pending)
                  (memq name che-plugin-enabled)
                  (not (che-plugin-active plugin))
                  (che-plugin--inject-ready-p plugin))
         (che-plugin-start name)))
     che-plugin--registry)))

(defun che-plugin-start-enabled ()
  "Start every plugin listed in `che-plugin-enabled'."
  (dolist (name che-plugin-enabled)
    (che-plugin-start name)))

(defun che-plugin-load-user-files ()
  "Load explicitly enabled user plugin files when allowed.
Each enabled plugin NAME maps to NAME.el under `che-plugin-directory';
unlisted Lisp files are never evaluated."
  (when (and che-plugin-load-user-directory
             (file-directory-p che-plugin-directory))
    (dolist (name che-plugin-enabled)
      (let ((file (expand-file-name
                   (concat (symbol-name name) ".el")
                   che-plugin-directory)))
        (when (file-regular-p file)
          (condition-case err
              (load file nil t)
            (error
             (che-log "[plugin] failed to load %s: %s"
                       file (error-message-string err)))))))))

(provide 'che-plugin)
;;; che-plugin.el ends here
