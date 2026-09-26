;;; che-input-hint.el --- Passive hints for chat input -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/licenses/1pl/

;; Author: che contributors
;; Keywords: chat, convenience

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Passive input hints are display-only text.  They never own focus, a
;; keymap, a selected candidate, or any part of the buffer's contents.
;; Providers are deliberately small synchronous functions so ordinary
;; typing cannot start I/O or model work.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defgroup che-input-hint nil
  "Passive hints beside the chat input area."
  :group 'chat
  :prefix "che-input-hint-")

(defcustom che-input-hint-limit 8
  "Maximum passive hint rows to display.

The accepted input contract bounds this value to 1 through 10 so hints
cannot take over the conversation window."
  :type '(integer :tag "Rows")
  :safe (lambda (value) (and (integerp value) (<= 1 value 10)))
  :set (lambda (symbol value)
         (set-default symbol (max 1 (min 10 value))))
  :group 'che-input-hint)

(defcustom che-input-hint-sort-order 'alphabetical
  "How passive hint candidates are ordered.

`alphabetical' is stable and is the default.  `frequency' puts higher
provider-supplied usage counts first, then uses the same lexical order."
  :type '(choice (const alphabetical) (const frequency))
  :group 'che-input-hint)

(defface che-input-hint-face
  '((t :inherit shadow))
  "Face for passive input hints."
  :group 'che-input-hint)

(cl-defstruct che-input-hint-candidate
  "One passive candidate supplied from bounded in-memory state."
  key completion display annotation frequency)

(cl-defstruct che-input-hint-model
  "A provider's passive hint model at one input position."
  source prefix anchor-start anchor-end candidates)

(defvar-local che-input-hint-providers nil
  "Ordered provider functions for the current buffer.")

(defvar-local che-input-hint--overlay nil
  "Zero-width overlay displaying the current passive hint.")

(defvar-local che-input-hint--last-model nil
  "Last rendered hint model, including direction and visible candidates.")

(defvar-local che-input-hint--last-command-state nil
  "Point and modification state observed after the last interactive command.")

(defun che-input-hint-register-provider (provider &optional append)
  "Register buffer-local PROVIDER, placing it first unless APPEND is non-nil.

PROVIDER takes no arguments and returns a `che-input-hint-model' or nil."
  (setq-local che-input-hint-providers
              (delete provider che-input-hint-providers))
  (setq che-input-hint-providers
        (if append
            (append che-input-hint-providers (list provider))
          (cons provider che-input-hint-providers))))

(defun che-input-hint-clear ()
  "Remove the passive hint from the current buffer."
  (when (overlayp che-input-hint--overlay)
    (delete-overlay che-input-hint--overlay))
  (setq che-input-hint--overlay nil
        che-input-hint--last-model nil))

(defun che-input-hint--lexical-less-p (left right)
  "Return non-nil when candidate LEFT sorts before RIGHT lexically."
  (let* ((left-name (che-input-hint-candidate-display left))
         (right-name (che-input-hint-candidate-display right))
         (left-folded (downcase left-name))
         (right-folded (downcase right-name)))
    (if (string= left-folded right-folded)
        (string-lessp left-name right-name)
      (string-lessp left-folded right-folded))))

(defun che-input-hint--candidate-less-p (left right)
  "Return non-nil when candidate LEFT should precede RIGHT."
  (let ((left-frequency (or (che-input-hint-candidate-frequency left) 0))
        (right-frequency (or (che-input-hint-candidate-frequency right) 0)))
    (if (and (eq che-input-hint-sort-order 'frequency)
             (/= left-frequency right-frequency))
        (> left-frequency right-frequency)
      (che-input-hint--lexical-less-p left right))))

(defun che-input-hint-visible-candidates (model &optional limit)
  "Return MODEL candidates matching its prefix, sorted and bounded by LIMIT."
  (let* ((prefix (downcase (or (che-input-hint-model-prefix model) "")))
         (maximum (max 1 (min 10 (or limit che-input-hint-limit))))
         (matching
          (seq-filter
           (lambda (candidate)
             ;; The name a candidate is *displayed* under can be a translation of
             ;; the name the reader types.  Matching only the display made every
             ;; command vanish in a localized session: the candidates were Chinese
             ;; and the prefix was not, so the list was computed, found empty, and
             ;; cleared -- the reader saw nothing at all.
             (let ((completion (downcase (or (che-input-hint-candidate-completion
                                              candidate)
                                             "")))
                   (key (downcase (or (che-input-hint-candidate-key candidate) ""))))
               (or (string-prefix-p prefix completion)
                   (and (not (string-empty-p key))
                        (string-prefix-p prefix key)))))
           (che-input-hint-model-candidates model))))
    (seq-take (sort (copy-sequence matching)
                    #'che-input-hint--candidate-less-p)
              maximum)))

(defun che-input-hint--window-rows (window position)
  "Return available (BELOW . ABOVE) rows around POSITION in WINDOW."
  (let* ((height (max 1 (window-body-height window)))
         (row (max 0 (count-screen-lines
                      (window-start window) position nil window)))
         (above (min height row))
         (below (max 0 (- height above 1))))
    (cons below above)))

(defun che-input-hint-placement (wanted below above)
  "Return (DIRECTION . COUNT) for WANTED rows and available BELOW/ABOVE."
  (cond
   ((<= wanted below) (cons 'below wanted))
   ((<= wanted above) (cons 'above wanted))
   ((>= below above) (cons 'below (min wanted below)))
   (t (cons 'above (min wanted above)))))

(defun che-input-hint--candidate-line (candidate)
  "Return one restrained display line for CANDIDATE."
  (let ((annotation (or (che-input-hint-candidate-annotation candidate) "")))
    (propertize
     (concat "  " (che-input-hint-candidate-display candidate) annotation)
     'face 'che-input-hint-face)))

(defun che-input-hint--announce (candidates)
  "Announce CANDIDATES in the echo area.

The overlay needs rows near the input, and a window can have none to give -- the
input line at the bottom of a short frame, a window whose whole height is the
conversation.  A list that cannot be drawn is not a list the reader has, so when
there is no room the candidates are named in the echo area instead.  The
interaction rule is unchanged: passive, non-selectable, the input untouched."
  (when candidates
    (message "%s"
             (mapconcat
              (lambda (candidate)
                (let ((name (or (and (fboundp 'che-input-hint-candidate-display)
                                     (che-input-hint-candidate-display candidate))
                                (che-input-hint-candidate-key candidate)
                                "")))
                  ;; A command's display name already carries its slash; a file
                  ;; path has none to carry.
                  (if (string-prefix-p "/" name) name (concat "/" name))))
              candidates "  "))))

(defun che-input-hint--display-string (candidates direction)
  "Return overlay text for CANDIDATES rendered in DIRECTION."
  (let ((body (string-join
               (mapcar #'che-input-hint--candidate-line candidates)
               "\n")))
    (if (eq direction 'above)
        (concat body "\n")
      (concat "\n" body))))

(defun che-input-hint--first-model ()
  "Return the first applicable provider model in the current buffer."
  (run-hook-with-args-until-success 'che-input-hint-providers))

(defun che-input-hint-refresh ()
  "Refresh the passive hint without changing input, point or window start."
  (unless (minibufferp)
    (let* ((model (che-input-hint--first-model))
           (window (get-buffer-window (current-buffer) t))
           (all (and model
                     (che-input-hint-visible-candidates model)))
           (starts (and all
                        (mapcar
                         (lambda (candidate)
                           (che-input-hint-candidate-display candidate))
                         all)))
           (signature
            (and model window (consp all)
                 (list :source (che-input-hint-model-source model)
                       :prefix (che-input-hint-model-prefix model)
                       :anchor-start
                       (che-input-hint-model-anchor-start model)
                       :anchor-end
                       (che-input-hint-model-anchor-end model)
                       :candidates starts))))
      ;; `post-command-hook' runs for scrolling and point motion as well as
      ;; typing.  An unchanged passive hint already moves with its markers;
      ;; remeasuring screen rows and resetting `window-start' here made every
      ;; unrelated command pay for input completion and disturbed readers.
      (unless (and (che-input-hint--placed-p che-input-hint--overlay)
                   (equal signature
                          (plist-get che-input-hint--last-model :signature)))
        (che-input-hint-clear)
        (when signature
          (let* ((rows (che-input-hint--window-rows
                        window (che-input-hint-model-anchor-end model)))
                 (placement (che-input-hint-placement
                             (length all) (car rows) (cdr rows)))
                 (direction (car placement))
                 (visible (seq-take all (cdr placement))))
            (when visible
              (let* ((saved-start (window-start window))
                     (position (if (eq direction 'above)
                                   (save-excursion
                                     (goto-char
                                      (che-input-hint-model-anchor-start model))
                                     (line-beginning-position))
                                 (che-input-hint-model-anchor-end model)))
                     (overlay (make-overlay position position nil t nil))
                     (text (che-input-hint--display-string visible direction)))
                (overlay-put
                 overlay
                 (if (eq direction 'above) 'before-string 'after-string)
                 text)
                ;; No `evaporate': an overlay with that property is deleted the
                ;; moment it is empty, and this one is zero-width by
                ;; construction -- so setting it deleted the hint as it was
                ;; made, which is why the list never appeared anywhere.  The
                ;; refresh on the next command is what removes it when the token
                ;; it belongs to is gone, and the marker it hangs on moves with
                ;; the text meanwhile.
                ;; An overlay nothing displays is not a list the reader has: a
                ;; live session produced an overlay with no position and no
                ;; buffer, while completion worked and no list appeared.  The
                ;; candidates are named in the echo area instead of being lost.
                (unless (che-input-hint--placed-p overlay)
                  (che-input-hint--announce visible))
                (setq che-input-hint--overlay overlay
                      che-input-hint--last-model
                      (list :signature signature
                            :source (che-input-hint-model-source model)
                            :prefix (che-input-hint-model-prefix model)
                            :direction direction
                            :candidates starts
                            :visible-candidates
                            (mapcar #'che-input-hint-candidate-display visible)))
                (set-window-start window saved-start t)))
            (unless visible
              ;; A window with no rows to give is not a reason to show nothing:
              ;; the candidates are named where they can be read.  Still passive,
              ;; still not selectable, input untouched.
              (che-input-hint--announce all))))))))

(defun che-input-hint--placed-p (overlay)
  "Return non-nil when OVERLAY is on screen in this buffer."
  (and (overlayp overlay)
       (eq (overlay-buffer overlay) (current-buffer))
       (overlay-start overlay)
       (overlay-end overlay)
       t))

(defun che-input-hint-restore-if-lost ()
  "Repaint the hint when a redraw removed the overlay that carried it.

The hint is an overlay anchored to the input text, and redraw work rewrites that
text -- the live region during a response, the prompt after a send -- which
deletes the overlay.  The refresh hook then declines to draw again, because it
only runs when the buffer's modification tick changes and a redraw does not change
it, so the list a reader just saw disappears and does not come back.

The check is two variable reads while a hint is on screen; only the case of a hint
that was owed and is gone recomputes anything."
  (when (and che-input-hint--last-model
             (or (not (overlayp che-input-hint--overlay))
                 ;; An overlay that belongs to no buffer, or to another one, is
                 ;; not on screen here.  It happens: the hint is created while
                 ;; another buffer is current, that buffer dies, and the overlay
                 ;; survives as a detached object while this cache still says a
                 ;; hint is displayed -- after which nothing repaints and the
                 ;; reader sees no list at all, which is exactly what was
                 ;; reported.  Treat it as lost.
                 (not (eq (overlay-buffer che-input-hint--overlay)
                          (current-buffer)))))
    (setq che-input-hint--last-model nil)
    (che-input-hint-refresh)))

(defun che-input-hint-refresh-after-command ()
  "Refresh hints only when an interactive command changed point or text.

Mouse-wheel scrolling changes only the window start.  Treating it like input
made a passive hint provider and its screen-row measurement run after every
wheel event while a response was already keeping Emacs busy."
  (let ((state (cons (point) (buffer-chars-modified-tick))))
    (unless (equal state che-input-hint--last-command-state)
      (setq che-input-hint--last-command-state state)
      (che-input-hint-refresh))))

(defconst che-input-hint-diagnosis-file "/tmp/che-hint-diagnosis.txt"
  "Where `che-hint-diagnose' writes what it found.")

(defun che-hint-diagnose ()
  "Write a diagnosis of the passive hint to a file and name it.

The hint is a view of three things that can each fail on their own: the token
bounds, the candidate model, and the rows a window can give.  When a reader
reports that no list appears there is no way to tell which from the outside, so
this records all three -- with a timeout on each step, because a step that blocks
would hang the reader's Emacs instead of answering."
  (interactive)
  (let* ((buffer (current-buffer))
         (window (get-buffer-window buffer t))
         (probe (lambda (function)
                  (condition-case err
                      (with-timeout (2 'timeout) (funcall function))
                    (error (list :threw (error-message-string err))))))
         (rows (funcall probe (lambda ()
                                (and window
                                     (che-input-hint--window-rows window (point-max))))))
         (payload (list :buffer (buffer-name)
                        :mode major-mode
                        :window (and window t)
                        :marker (and (markerp che-ui--input-overlay)
                                     (marker-position che-ui--input-overlay))
                        :point (point)
                        :point-max (point-max)
                        :input (and (markerp che-ui--input-overlay)
                                    (buffer-substring-no-properties
                                     (marker-position che-ui--input-overlay)
                                     (point-max)))
                        :providers (and (boundp 'che-input-hint-providers)
                                        (length che-input-hint-providers))
                        :bounds (funcall probe #'che-ui--command-token-bounds)
                        :model (funcall probe (lambda ()
                                                (and (che-ui--command-hint-model) t)))
                        :visible (funcall probe
                                          (lambda ()
                                            (length (che-input-hint-visible-candidates
                                                     (che-ui--command-hint-model)))))
                        :rows rows
                        :placement (and (consp rows)
                                        (che-input-hint-placement 1 (car rows) (cdr rows)))
                        :refresh (funcall probe (lambda ()
                                                  (che-input-hint-refresh)
                                                  t))
                        :overlay (and (overlayp che-input-hint--overlay) t)
                        :side (and (overlayp che-input-hint--overlay)
                                   (if (overlay-get che-input-hint--overlay 'after-string)
                                       'after 'before))
                        :overlay-position (and (overlayp che-input-hint--overlay)
                                               (overlay-start che-input-hint--overlay))
                        :window-span (and window (list (window-start window)
                                                       (window-end window t)))
                        :text (let ((text (and (overlayp che-input-hint--overlay)
                                               (or (overlay-get che-input-hint--overlay
                                                                'after-string)
                                                   (overlay-get che-input-hint--overlay
                                                                'before-string)))))
                                (and text (substring-no-properties
                                           text 0 (min 120 (length text))))))))
    (with-temp-file che-input-hint-diagnosis-file
      (insert (format "%S\n" payload)))
    (message "Hint diagnosis written to %s" che-input-hint-diagnosis-file)))

(provide 'che-input-hint)
;;; che-input-hint.el ends here
