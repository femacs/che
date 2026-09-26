;;; che-mdp-view.el --- Two visible readings of an MDP payload -*- lexical-binding: t; -*-

;;; Commentary:

;; MDP is readable Markdown and structured data at the same time.  Looking
;; at only one side misses the point: the document view says what a person
;; sees, while the machine view says what a program actually extracted.
;;
;; The codec stays in core and knows nothing about buffers.  This UI module
;; owns the one interactive command that puts both readings beside each
;; other.

;;; Code:

(require 'che-markdown)
(require 'che-mdp)

(defface che-mdp-view-machine
  '((t :inherit fixed-pitch))
  "The parsed, typed reading of an MDP payload."
  :group 'chat)

(defconst che-mdp-view-buffer-name "*Chat MDP Preview*"
  "Buffer used by `che-mdp-preview-region'.")

(defvar-local che-mdp-view-source-buffer nil
  "Buffer from which the MDP preview was made.")

(define-derived-mode che-mdp-view-mode special-mode "Chat-MDP"
  "Major mode for comparing the two readings of an MDP payload."
  (che-markdown-setup-buffer)
  (setq-local truncate-lines nil))

(defun che-mdp-view--heading (title)
  "Return TITLE as a rendered section heading."
  (che-markdown-render (concat "## " title)))

(defun che-mdp-view--machine (value)
  "Return VALUE's machine view with a stable fixed-pitch metric."
  (let ((view (che-mdp-machine-view value)))
    (when (> (length view) 0)
      (add-face-text-property 0 (length view) 'che-mdp-view-machine t view))
    view))

(defun che-mdp-view-render (source)
  "Return SOURCE as an MDP document view followed by its machine view.

Parse failures keep the document visible and show the MDP error code and
line in place of the machine view."
  (let ((value (che-mdp-parse source)))
    (concat
     (che-mdp-view--heading "MDP Document View")
     "\n\n"
     (che-markdown-render source)
     "\n\n"
     (che-mdp-view--heading
      (if (che-mdp-error-p value) "MDP Parse Error" "MDP Machine View"))
     "\n\n"
     (if (che-mdp-error-p value)
         (propertize (che-mdp-error-message value) 'face 'error)
       (che-mdp-view--machine value))
     "\n")))

;;;###autoload
(defun che-mdp-preview-region (begin end)
  "Preview the MDP payload between BEGIN and END in two readings.

The region is required because a chat buffer contains role labels,
prompts and several messages that are not one payload."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (user-error "Select one MDP payload before previewing it")))
  (let ((source (buffer-substring-no-properties begin end))
        (origin (current-buffer))
        (preview (get-buffer-create che-mdp-view-buffer-name)))
    (with-current-buffer preview
      (che-mdp-view-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (che-mdp-view-render source))
        (goto-char (point-min)))
      (setq-local che-mdp-view-source-buffer origin))
    (pop-to-buffer preview)))

(provide 'che-mdp-view)
;;; che-mdp-view.el ends here
