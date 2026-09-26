;;; test-che-input-history.el --- Tests for input recall -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;;; Commentary:

;; The chat surface had no input history at all: `M-p' was unbound and
;; `che-ui-previous-message' printed "not yet implemented".  These cover
;; the ring, its persistence, and the two things that separate usable
;; recall from annoying recall -- a draft that survives entering the ring,
;; and a position that is per buffer rather than global.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-input-history)

(defmacro test-history--with-store (&rest body)
  "Run BODY against an empty history kept in a temporary file."
  `(che-test-with-temp-dir
    (let ((che-input-history nil)
          (che-input-history--loaded t)
          (che-input-history-max 200)
          (che-input-history-file
           (expand-file-name "input-history.eld" temp-dir)))
      ,@body)))

;; ------------------------------------------------------------------
;; The ring
;; ------------------------------------------------------------------

(ert-deftest che-input-history-remembers-what-was-sent ()
  "Newest first, which is the order recall walks."
  (test-history--with-store
   (che-input-history-add "first")
   (che-input-history-add "second")
   (should (equal (che-input-history-entries) '("second" "first")))))

(ert-deftest che-input-history-ignores-blank-input ()
  "Whitespace is not a question anyone wants back."
  (test-history--with-store
   (che-input-history-add "   ")
   (che-input-history-add "")
   (should (null (che-input-history-entries)))))

(ert-deftest che-input-history-collapses-an-immediate-repeat ()
  "Sending the same line twice should not cost two slots."
  (test-history--with-store
   (che-input-history-add "same")
   (che-input-history-add "same")
   (should (equal (che-input-history-entries) '("same")))))

(ert-deftest che-input-history-keeps-a-repeat-that-is-not-adjacent ()
  "Coming back to a question later is a real entry."
  (test-history--with-store
   (che-input-history-add "a")
   (che-input-history-add "b")
   (che-input-history-add "a")
   (should (equal (che-input-history-entries) '("a" "b" "a")))))

(ert-deftest che-input-history-stops-growing-at-the-limit ()
  "A ring with no ceiling is a file that grows forever."
  (test-history--with-store
   (let ((che-input-history-max 3))
     (dolist (text '("1" "2" "3" "4" "5"))
       (che-input-history-add text))
     (should (equal (che-input-history-entries) '("5" "4" "3"))))))

(ert-deftest che-input-history-trims-what-it-stores ()
  "Trailing newlines from the input area are not part of the question."
  (test-history--with-store
   (che-input-history-add "  ask this  ")
   (should (equal (che-input-history-entries) '("ask this")))))

;; ------------------------------------------------------------------
;; Persistence
;; ------------------------------------------------------------------

(ert-deftest che-input-history-survives-a-restart ()
  "The point of a file is to still be there next time."
  (test-history--with-store
   (che-input-history-add "remembered")
   (let ((che-input-history nil)
         (che-input-history--loaded nil))
     (should (equal (che-input-history-entries) '("remembered"))))))

(ert-deftest che-input-history-survives-a-corrupt-file ()
  "An unreadable history costs a recall; signalling costs the session."
  (test-history--with-store
   (with-temp-file che-input-history-file
     (insert "(this is not . a well formed"))
   (let ((che-input-history nil)
         (che-input-history--loaded nil))
     (should (null (che-input-history-entries))))))

(ert-deftest che-input-history-rejects-a-file-of-the-wrong-shape ()
  "A list of non-strings is not a history, however well formed."
  (test-history--with-store
   (with-temp-file che-input-history-file
     (insert "(1 2 3)"))
   (let ((che-input-history nil)
         (che-input-history--loaded nil))
     (should (null (che-input-history-entries))))))

;; ------------------------------------------------------------------
;; Walking it
;; ------------------------------------------------------------------

(defun test-history--walker ()
  "Return a getter and setter over one string, as the input area would be."
  (let ((text ""))
    (list (lambda () text)
          (lambda (new) (setq text (or new "")))
          (lambda () text))))

(ert-deftest che-input-history-walks-back-and-forth ()
  "M-p goes older, M-n goes newer, repeatedly."
  (test-history--with-store
   (dolist (text '("oldest" "middle" "newest"))
     (che-input-history-add text))
   (with-temp-buffer
     (let* ((w (test-history--walker))
            (get (nth 0 w)) (set (nth 1 w)) (peek (nth 2 w)))
       (che-input-history-walk 1 get set)
       (should (equal (funcall peek) "newest"))
       (che-input-history-walk 1 get set)
       (should (equal (funcall peek) "middle"))
       (che-input-history-walk 1 get set)
       (should (equal (funcall peek) "oldest"))
       (che-input-history-walk -1 get set)
       (should (equal (funcall peek) "middle"))))))

(ert-deftest che-input-history-stops-at-the-oldest-entry ()
  "Walking past the end stays put rather than wrapping to the newest."
  (test-history--with-store
   (che-input-history-add "only")
   (with-temp-buffer
     (let* ((w (test-history--walker))
            (get (nth 0 w)) (set (nth 1 w)) (peek (nth 2 w)))
       (che-input-history-walk 1 get set)
       (che-input-history-walk 1 get set)
       (che-input-history-walk 1 get set)
       (should (equal (funcall peek) "only"))))))

(ert-deftest che-input-history-gives-the-draft-back ()
  "A half-written line is not lost to a stray M-p.

Walking out of the ring past the newest entry restores whatever was being
typed when the walk began."
  (test-history--with-store
   (che-input-history-add "sent earlier")
   (with-temp-buffer
     (let* ((text "half written thought")
            (get (lambda () text))
            (set (lambda (new) (setq text (or new "")))))
       (che-input-history-walk 1 get set)
       (should (equal text "sent earlier"))
       (che-input-history-walk -1 get set)
       (should (equal text "half written thought"))))))

(ert-deftest che-input-history-position-is-per-buffer ()
  "Walking history in one session must not move another's cursor."
  (test-history--with-store
   (che-input-history-add "a")
   (che-input-history-add "b")
   (let ((one (generate-new-buffer " *one*"))
         (two (generate-new-buffer " *two*")))
     (unwind-protect
         (let* ((w (test-history--walker))
                (get (nth 0 w)) (set (nth 1 w)))
           (with-current-buffer one
             (che-input-history-walk 1 get set)
             (che-input-history-walk 1 get set)
             (should (= che-input-history--position 1)))
           (with-current-buffer two
             (should-not che-input-history--position)))
       (kill-buffer one)
       (kill-buffer two)))))

(ert-deftest che-input-history-walking-an-empty-ring-does-nothing ()
  "Nothing to recall is not an error."
  (test-history--with-store
   (with-temp-buffer
     (let* ((w (test-history--walker))
            (get (nth 0 w)) (set (nth 1 w)) (peek (nth 2 w)))
       (should-not (che-input-history-walk 1 get set))
       (should (equal (funcall peek) ""))))))

(provide 'test-che-input-history)
;;; test-che-input-history.el ends here
