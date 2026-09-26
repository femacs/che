;;; che-skill.el --- Declarative, lazy agent knowledge packs -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; A skill contributes knowledge and declares what runtime capabilities it
;; expects.  Manifests are data only: discovery indexes file names, while the
;; manifest and its instructions are parsed only when a profile selects it.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'che-extension-trust)

(defgroup che-skill nil
  "Declarative knowledge packs for agent profiles."
  :group 'chat)

(defconst che-skill-manifest-fields
  '(id revision description instructions tools capabilityRequirements)
  "Exact fields in one skill manifest.")

(defcustom che-skill-user-directory
  (expand-file-name "skills/" (expand-file-name "~/.che/"))
  "Directory containing user skill manifests."
  :type 'directory
  :group 'che-skill)

(defcustom che-skill-project-directory-name ".chat/skills"
  "Project-relative directory containing skill manifests."
  :type 'string
  :group 'che-skill)

(defcustom che-skill-additional-directories nil
  "Additional skill manifest directories, in increasing priority order."
  :type '(repeat directory)
  :group 'che-skill)

(defcustom che-skill-manifest-max-bytes (* 256 1024)
  "Maximum accepted size of one skill manifest."
  :type 'integer
  :group 'che-skill)

(defcustom che-skill-instructions-max-chars (* 64 1024)
  "Maximum instruction text accepted from one skill."
  :type 'integer
  :group 'che-skill)

(cl-defstruct
    (che-skill
     (:constructor che-skill-create
                   (&key id revision description instructions tools
                         capability-requirements source path digest)))
  "One validated skill declaration."
  id revision description instructions tools
  capability-requirements source path digest)

(cl-defstruct (che-skill--candidate
               (:constructor che-skill--candidate-create))
  id path scope priority)

(defvar che-skill--registry (make-hash-table :test 'eq)
  "Explicit skill declarations keyed by id.")

(defvar che-skill--candidates (make-hash-table :test 'eq)
  "Discovered manifest candidates keyed by id.")

(defvar che-skill--discovery-root nil
  "Canonical project root used for the current candidate index.")

(defvar che-skill--discovered-p nil
  "Whether the candidate index has been populated at least once.")

(defun che-skill--validate (skill)
  "Validate and return SKILL."
  (unless (che-skill-p skill)
    (error "Not a skill declaration: %S" skill))
  (let ((instructions (or (che-skill-instructions skill) "")))
    (unless (symbolp (che-skill-id skill))
      (error "Skill id must be a symbol"))
    (unless (and (stringp (che-skill-revision skill))
                 (not (string-empty-p (che-skill-revision skill)))
                 (or (null (che-skill-description skill))
                     (stringp (che-skill-description skill)))
                 (stringp instructions))
      (error (concat "Skill revision must be nonempty text; "
                     "description and instructions must be text")))
    (when (> (length instructions) che-skill-instructions-max-chars)
      (error "Skill instructions exceed the configured limit: %s"
             (che-skill-id skill)))
    (unless (seq-every-p #'symbolp (or (che-skill-tools skill) nil))
      (error "Skill tools must be symbols: %s" (che-skill-id skill)))
    (cl-loop for (key _value) on
             (che-skill-capability-requirements skill) by #'cddr
             do (che-skill-capability-key
                 (if (keywordp key)
                     (substring (symbol-name key) 1)
                   key))))
  skill)

(defun che-skill--json-get (object key)
  "Return declared KEY from parsed JSON OBJECT."
  (alist-get (symbol-name key) object nil nil #'equal))

(defun che-skill--exact-json-object-p (object fields)
  "Return non-nil when JSON OBJECT contains exact declared FIELDS."
  (che-skill--json-object-fields-p object fields fields))

(defun che-skill--json-object-fields-p (object allowed required)
  "Return non-nil when OBJECT has unique ALLOWED keys and all REQUIRED keys."
  (let ((allowed-names (mapcar #'symbol-name allowed))
        (required-names (mapcar #'symbol-name required))
        seen
        valid)
    (setq valid (proper-list-p object))
    (while (and valid object)
      (let* ((entry (pop object))
             (key (and (consp entry) (car entry))))
        (setq valid
              (and (stringp key)
                   (member key allowed-names)
                   (not (member key seen))))
        (push key seen)))
    (and valid
         (seq-every-p (lambda (name) (member name seen)) required-names))))

(defun che-skill--false-to-nil (value)
  "Normalize JSON false VALUE to nil."
  (if (eq value :json-false) nil value))

(defun che-skill--symbol (value field)
  "Return VALUE as a symbol suitable for FIELD."
  (cond ((symbolp value) value)
        ((and (stringp value) (not (string-empty-p value))) (intern value))
        (t (error "Skill %s must name a symbol: %S" field value))))

(defun che-skill--symbol-list (value field)
  "Return JSON array VALUE as a symbol list for FIELD."
  (cond ((null value) nil)
        ((listp value)
         (mapcar (lambda (item) (che-skill--symbol item field)) value))
        ((vectorp value)
         (mapcar (lambda (item) (che-skill--symbol item field))
                 (append value nil)))
        (t (error "Skill %s must be an array" field))))

(defun che-skill--requirements (object)
  "Normalize capability requirement JSON OBJECT to a keyword plist."
  (let (requirements)
    (dolist (entry object)
      (let* ((name (if (symbolp (car entry))
                       (symbol-name (car entry))
                     (car entry)))
             (key (che-skill-capability-key name))
             (value (che-skill--false-to-nil (cdr entry))))
        (setq requirements
              (plist-put requirements key
                         (cond ((vectorp value) (append value nil))
                               (t value))))))
    requirements))

(defun che-skill-capability-key (name)
  "Return the canonical model capability keyword for NAME."
  (let ((plain (if (symbolp name) (symbol-name name) name)))
    (or (cdr (assoc plain
                    '(("stream" . :stream)
                      ("tools" . :tools)
                      ("toolChoice" . :tool-choice)
                      ("tool-choice" . :tool-choice)
                      ("reasoning" . :reasoning)
                      ("inputModalities" . :input-modalities)
                      ("input-modalities" . :input-modalities)
                      ("structuredOutput" . :structured-output)
                      ("structured-output" . :structured-output)
                      ("contextWindow" . :context-window)
                      ("context-window" . :context-window)
                      ("maxOutputTokens" . :max-output-tokens)
                      ("max-output-tokens" . :max-output-tokens)
                      ("supportedOptions" . :supported-options)
                      ("supported-options" . :supported-options))))
        (error "Unknown model capability requirement: %s" name))))

(defun che-skill--manifest-id (path)
  "Return the skill id encoded by manifest PATH."
  (intern (string-remove-suffix
           ".skill.json" (file-name-nondirectory path))))

(defun che-skill--candidate-less-p (left right)
  "Return non-nil when candidate LEFT has lower precedence than RIGHT."
  (let ((lp (che-skill--candidate-priority left))
        (rp (che-skill--candidate-priority right)))
    (if (= lp rp)
        (string< (che-skill--candidate-path left)
                 (che-skill--candidate-path right))
      (< lp rp))))

(defun che-skill--index-directory (directory scope priority)
  "Index manifests under DIRECTORY with SCOPE and PRIORITY."
  (when (file-directory-p directory)
    (dolist (path (directory-files directory t "\\.skill\\.json\\'" t))
      (let* ((id (che-skill--manifest-id path))
             (candidate (che-skill--candidate-create
                         :id id :path path :scope scope :priority priority)))
        (puthash id
                 (cons candidate (gethash id che-skill--candidates))
                 che-skill--candidates)))))

(defun che-skill-discover (&optional project-root)
  "Refresh the lazy skill index for optional PROJECT-ROOT.

No manifest body is parsed by this operation."
  (clrhash che-skill--candidates)
  (setq che-skill--discovery-root
        (and project-root
             (che-extension--canonical-directory project-root)))
  (setq che-skill--discovered-p t)
  (che-skill--index-directory che-skill-user-directory 'user 10)
  (cl-loop for directory in che-skill-additional-directories
           for priority from 20
           do (che-skill--index-directory directory 'additional priority))
  (when (and project-root
             (che-extension-project-trusted-p project-root))
    (che-skill--index-directory
     (expand-file-name che-skill-project-directory-name project-root)
     'project 100))
  che-skill--candidates)

(defun che-skill-register (skill)
  "Register explicit SKILL, replacing an explicit declaration of its id."
  (che-skill--validate skill)
  (puthash (che-skill-id skill) skill che-skill--registry)
  skill)

(defun che-skill-unregister (id)
  "Remove explicit skill ID and return non-nil when it existed."
  (prog1 (gethash id che-skill--registry)
    (remhash id che-skill--registry)))

(defun che-skill--read-file (candidate)
  "Parse and validate one skill CANDIDATE."
  (let* ((path (che-skill--candidate-path candidate))
         (attributes (file-attributes path))
         (size (and attributes (file-attribute-size attributes))))
    (unless (and size (<= size che-skill-manifest-max-bytes))
      (error "Skill manifest is too large: %s" path))
    (with-temp-buffer
      (insert-file-contents path)
      (let* ((text (buffer-string))
             (object (let ((json-object-type 'alist)
                           (json-array-type 'list)
                           (json-key-type 'string)
                           (json-null nil)
                           (json-false :json-false))
                       (json-read-from-string text)))
             (id (che-skill--symbol
                  (che-skill--json-get object 'id) "id"))
             (instructions
              (or (che-skill--json-get object 'instructions) "")))
        (unless (che-skill--exact-json-object-p
                 object che-skill-manifest-fields)
          (error "Skill manifest has invalid fields: %s" path))
        (unless (eq id (che-skill--candidate-id candidate))
          (error "Skill id %s does not match manifest name %s" id path))
        (unless (and (stringp instructions)
                     (<= (length instructions)
                         che-skill-instructions-max-chars))
          (error "Skill instructions are invalid or too large: %s" path))
        (che-skill--validate
         (che-skill-create
          :id id
          :revision (che-skill--json-get object 'revision)
          :description (or (che-skill--json-get object 'description) "")
          :instructions instructions
          :tools (che-skill--symbol-list
                  (che-skill--json-get object 'tools) "tools")
          :capability-requirements
          (che-skill--requirements
           (or (che-skill--json-get object 'capabilityRequirements) nil))
          :source (che-skill--candidate-scope candidate)
          :path path
          :digest (secure-hash 'sha256 text)))))))

(defun che-skill-resolve (id &optional project-root)
  "Resolve skill ID for optional PROJECT-ROOT, loading it on demand."
  (let ((id (che-skill--symbol id "id")))
    (or (gethash id che-skill--registry)
        (progn
          (unless (and che-skill--discovered-p
                       (equal che-skill--discovery-root
                              (and project-root
                                   (che-extension--canonical-directory
                                    project-root))))
            (che-skill-discover project-root))
          ;; A manifest may have appeared since startup.  Refresh once on a
          ;; miss; successful lookups remain metadata-only and allocation
          ;; free until the selected manifest is parsed below.
          (unless (gethash id che-skill--candidates)
            (che-skill-discover project-root))
          (when-let* ((candidates (gethash id che-skill--candidates))
                      (candidate (car (last
                                       (sort (copy-sequence candidates)
                                             #'che-skill--candidate-less-p)))))
            (che-skill--read-file candidate)))
        (error "Unknown skill: %s" id))))

(defun che-skill-list (&optional project-root)
  "Return skill ids visible for optional PROJECT-ROOT without loading them."
  (che-skill-discover project-root)
  (let (ids)
    (maphash (lambda (id _skill) (cl-pushnew id ids)) che-skill--registry)
    (maphash (lambda (id _candidates) (cl-pushnew id ids))
             che-skill--candidates)
    (sort ids (lambda (left right)
                (string< (symbol-name left) (symbol-name right))))))

(provide 'che-skill)
;;; che-skill.el ends here
