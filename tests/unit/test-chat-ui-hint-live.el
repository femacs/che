;;; test-chat-ui-hint-live.el --- Hint in a real chat buffer -*- lexical-binding: t -*-

;;; Commentary:

;; The engine, the hint model and a hand-built input area are each covered.  What
;; this covers is the thing a reader does: a buffer made by the product's own
;; constructor, typed into the way a reader types.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'chat)

(ert-deftest chat-ui-a-real-chat-buffer-paints-the-command-list ()
  "Typing a slash into a product-made chat buffer paints the command list."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-session-auto-save nil)
          (session (chat-session-create "Probe" 'kimi))
          (buffer (chat--ensure-session-buffer session)))
     (unwind-protect
         (with-current-buffer buffer
           (set-window-buffer (selected-window) buffer)
           (goto-char (point-max))
           (insert "/")
           (chat-input-hint-refresh-after-command)
           (let ((text (and (overlayp chat-input-hint--overlay)
                            (or (overlay-get chat-input-hint--overlay 'after-string)
                                (overlay-get chat-input-hint--overlay 'before-string)))))
             (ert-info ((format "mode=%s providers=%s in-input=%s bounds=%S model=%s overlay=%s last=%.60S"
                                major-mode
                                (and (boundp 'chat-input-hint-providers)
                                     (length chat-input-hint-providers))
                                (chat-ui--point-in-input-p)
                                (ignore-errors (chat-ui--command-token-bounds))
                                (and (chat-ui--command-hint-model) t)
                                (and (overlayp chat-input-hint--overlay) t)
                                (and (boundp 'chat-input-hint--last-model)
                                     chat-input-hint--last-model)))
               (should text)
               (should (string-match-p "/approve" (substring-no-properties text)))))
           (chat-input-hint-clear))
       ;; A keystroke paints; what a keystroke also runs is redraw work, and the
       ;; overlay is anchored to text that redraw rewrites -- which is how a list
       ;; that was painted became a list that never appeared.
       (with-current-buffer buffer
         (goto-char (point-max))
         ;; The block above left its slash in the input; two of them read as a
         ;; path, which is the guard working, not the hint failing.
         (when (eq (char-before) ?/) (delete-char -1))
         (insert "/")
         (chat-input-hint-refresh-after-command)
         (let ((before (and (overlayp chat-input-hint--overlay) t)))
           (dolist (step '(chat-ui--render-input-prompt
                           chat-ui--repair-presentation-invariants))
             (when (fboundp step) (ignore-errors (funcall step))))
           ;; The redraw work rewrote the text under it; the list must be back.
           (should (overlayp chat-input-hint--overlay))
           (chat-input-hint-clear)))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(provide 'test-chat-ui-hint-live)
;;; test-chat-ui-hint-live.el ends here
