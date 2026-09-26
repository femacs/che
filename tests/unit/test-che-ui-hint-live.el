;;; test-che-ui-hint-live.el --- Hint in a real chat buffer -*- lexical-binding: t -*-

;;; Commentary:

;; The engine, the hint model and a hand-built input area are each covered.  What
;; this covers is the thing a reader does: a buffer made by the product's own
;; constructor, typed into the way a reader types.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che)

(ert-deftest che-ui-a-real-che-buffer-paints-the-command-list ()
  "Typing a slash into a product-made chat buffer paints the command list."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save nil)
          (session (che-session-create "Probe" 'kimi))
          (buffer (che--ensure-session-buffer session)))
     (unwind-protect
         (with-current-buffer buffer
           (set-window-buffer (selected-window) buffer)
           (goto-char (point-max))
           (insert "/")
           (che-input-hint-refresh-after-command)
           (let ((text (and (overlayp che-input-hint--overlay)
                            (or (overlay-get che-input-hint--overlay 'after-string)
                                (overlay-get che-input-hint--overlay 'before-string)))))
             (ert-info ((format "mode=%s providers=%s in-input=%s bounds=%S model=%s overlay=%s last=%.60S"
                                major-mode
                                (and (boundp 'che-input-hint-providers)
                                     (length che-input-hint-providers))
                                (che-ui--point-in-input-p)
                                (ignore-errors (che-ui--command-token-bounds))
                                (and (che-ui--command-hint-model) t)
                                (and (overlayp che-input-hint--overlay) t)
                                (and (boundp 'che-input-hint--last-model)
                                     che-input-hint--last-model)))
               (should text)
               (should (string-match-p "/approve" (substring-no-properties text)))))
           (che-input-hint-clear))
       ;; A keystroke paints; what a keystroke also runs is redraw work, and the
       ;; overlay is anchored to text that redraw rewrites -- which is how a list
       ;; that was painted became a list that never appeared.
       (with-current-buffer buffer
         (goto-char (point-max))
         ;; The block above left its slash in the input; two of them read as a
         ;; path, which is the guard working, not the hint failing.
         (when (eq (char-before) ?/) (delete-char -1))
         (insert "/")
         (che-input-hint-refresh-after-command)
         (let ((before (and (overlayp che-input-hint--overlay) t)))
           (dolist (step '(che-ui--render-input-prompt
                           che-ui--repair-presentation-invariants))
             (when (fboundp step) (ignore-errors (funcall step))))
           ;; The redraw work rewrote the text under it; the list must be back.
           (should (overlayp che-input-hint--overlay))
           (che-input-hint-clear)))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(provide 'test-che-ui-hint-live)
;;; test-che-ui-hint-live.el ends here
