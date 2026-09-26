;;; test-che-input-hint.el --- Passive input hint tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'che-input-hint)

(defun che-input-hint-test--candidate (name &optional frequency)
  "Return a test candidate named NAME with FREQUENCY."
  (make-che-input-hint-candidate
   :key name :completion name :display (concat "/" name)
   :annotation "" :frequency frequency))

(ert-deftest che-input-hint-filters-sorts-and-bounds-candidates ()
  (let* ((che-input-hint-sort-order 'alphabetical)
         (model (make-che-input-hint-model
                 :prefix "s"
                 :candidates
                 (list (che-input-hint-test--candidate "stage")
                       (che-input-hint-test--candidate "help")
                       (che-input-hint-test--candidate "send")
                       (che-input-hint-test--candidate "save"))))
         (visible (che-input-hint-visible-candidates model 2)))
    (should (equal (mapcar #'che-input-hint-candidate-display visible)
                   '("/save" "/send")))))

(ert-deftest che-input-hint-frequency-ties-fall-back-to-lexical-order ()
  (let* ((che-input-hint-sort-order 'frequency)
         (model (make-che-input-hint-model
                 :prefix ""
                 :candidates
                 (list (che-input-hint-test--candidate "stage" 2)
                       (che-input-hint-test--candidate "send" 5)
                       (che-input-hint-test--candidate "save" 2)
                       (che-input-hint-test--candidate "help" 0))))
         (visible (che-input-hint-visible-candidates model)))
    (should (equal (mapcar #'che-input-hint-candidate-display visible)
                   '("/send" "/save" "/stage" "/help")))))

(ert-deftest che-input-hint-limit-is-hard-capped-at-ten ()
  (let* ((model (make-che-input-hint-model
                 :prefix ""
                 :candidates
                 (mapcar (lambda (number)
                           (che-input-hint-test--candidate
                            (format "command-%02d" number)))
                         (number-sequence 1 20)))))
    (should (= 10 (length (che-input-hint-visible-candidates model 99))))))

(ert-deftest che-input-hint-placement-prefers-below-then-above ()
  (should (equal (che-input-hint-placement 4 5 9) '(below . 4)))
  (should (equal (che-input-hint-placement 4 2 8) '(above . 4)))
  (should (equal (che-input-hint-placement 8 3 2) '(below . 3)))
  (should (equal (che-input-hint-placement 8 1 3) '(above . 3))))

(ert-deftest che-input-hint-overlay-is-display-only-and-focus-free ()
  (save-window-excursion
    (let ((buffer (generate-new-buffer " *che-input-hint-test*")))
      (unwind-protect
          (progn
            (switch-to-buffer buffer)
            (insert "/s")
            (goto-char (point-max))
            (let ((before (buffer-string))
                  (before-point (point))
                  (before-start (window-start)))
              (setq-local
               che-input-hint-providers
               (list
                (lambda ()
                  (make-che-input-hint-model
                   :source 'test :prefix "s"
                   :anchor-start (point-min) :anchor-end (point-max)
                   :candidates
                   (list (che-input-hint-test--candidate "send")
                         (che-input-hint-test--candidate "stage"))))))
              (che-input-hint-refresh)
              (should (overlayp che-input-hint--overlay))
              (should-not (overlay-get che-input-hint--overlay 'keymap))
              (should-not (overlay-get che-input-hint--overlay 'mouse-face))
              (should (equal before (buffer-string)))
              (should (= before-point (point)))
              (should (= before-start (window-start)))
              (che-input-hint-clear)
              (should-not che-input-hint--overlay)))
        (kill-buffer buffer)))))

(ert-deftest che-input-hint-unchanged-refresh-does-not-remeasure-the-window ()
  "Scrolling past an unchanged passive hint performs no layout work."
  (save-window-excursion
    (let ((buffer (generate-new-buffer " *che-input-hint-cache-test*"))
          (measurements 0))
      (unwind-protect
          (progn
            (switch-to-buffer buffer)
            (insert "/s")
            (goto-char (point-max))
            (setq-local
             che-input-hint-providers
             (list
              (lambda ()
                (make-che-input-hint-model
                 :source 'test :prefix "s"
                 :anchor-start (point-min) :anchor-end (point-max)
                 :candidates
                 (list (che-input-hint-test--candidate "send"))))))
            ;; The rule under test is about a hint that *is* on screen.  Whether
            ;; an overlay of this shape has a position is the subject of its own
            ;; test: a batch buffer produced overlays that were detached the
            ;; moment they were made, and a detached overlay must be repainted,
            ;; which is the opposite of what this test asserts.
            (cl-letf (((symbol-function 'che-input-hint--window-rows)
                       (lambda (&rest _)
                         (setq measurements (1+ measurements))
                         '(10 . 10)))
                      ((symbol-function 'che-input-hint--placed-p)
                       (lambda (_overlay) t)))
              (che-input-hint-refresh)
              (che-input-hint-refresh))
            (should (= measurements 1)))
        (kill-buffer buffer)))))

(ert-deftest che-input-hint-wheel-only-command-does-not-refresh ()
  "A command changing only window position does no hint work."
  (with-temp-buffer
    (setq-local che-input-hint--last-command-state
                (cons (point) (buffer-chars-modified-tick)))
    (let ((refreshes 0))
      (cl-letf (((symbol-function 'che-input-hint-refresh)
                 (lambda () (setq refreshes (1+ refreshes)))))
        (che-input-hint-refresh-after-command)
        (should (= refreshes 0))
        (insert "x")
        (che-input-hint-refresh-after-command)
        (should (= refreshes 1))))))

;;; test-che-input-hint.el ends here

(ert-deftest che-input-hint-announces-when-no-window-rows-are-left ()
  "A list that cannot be drawn is named in the echo area instead.

The overlay needs rows beside the input, and a window can have none to give: the
input line on the last row of a short frame, or a window whose whole height is the
conversation.  Showing nothing there is showing nothing, so the candidates are
named where they can be read -- still passive, still not selectable, input
untouched."
  (with-temp-buffer
    (set-window-buffer (selected-window) (current-buffer))
    (che-ui--setup-input-area)
    (setq-local che-input-hint-providers nil)
    (che-input-hint-register-provider #'che-ui--command-hint-model t)
    (insert "/s")
    (let ((said nil))
      (cl-letf (((symbol-function 'che-input-hint--window-rows)
                 (lambda (&rest _) (cons 0 0)))
                ((symbol-function 'message)
                 (lambda (format &rest args)
                   (setq said (apply #'format format args)))))
        (che-input-hint-refresh)
        (should said)
        (should (string-match-p "/send" said))
        (should-not (overlayp che-input-hint--overlay))))))

(ert-deftest che-input-hint-diagnose-records-what-the-reader-cannot-see ()
  "The diagnosis names all three failures, with a timeout on each."
  (let ((che-input-hint-diagnosis-file (make-temp-file "hint-diag" nil ".txt")))
    (unwind-protect
        (with-temp-buffer
          (set-window-buffer (selected-window) (current-buffer))
          (che-ui--setup-input-area)
          (setq-local che-input-hint-providers nil)
          (che-input-hint-register-provider #'che-ui--command-hint-model t)
          (insert "/cm")
          (call-interactively #'che-hint-diagnose)
          (with-temp-buffer
            (insert-file-contents che-input-hint-diagnosis-file)
            (let ((payload (read (current-buffer))))
              (should (equal "/cm" (plist-get payload :input)))
              (should (plist-get payload :bounds))
              (should (eq t (plist-get payload :model)))
              (should (= 1 (plist-get payload :visible)))
              (should (plist-get payload :refresh))
              (should (plist-get payload :overlay)))))
      (delete-file che-input-hint-diagnosis-file))))

(ert-deftest che-input-hint-restore-treats-a-foreign-overlay-as-lost ()
  "An overlay in another buffer, or in none, is not a hint on screen.

A live session showed exactly this: the variable held an overlay with
`overlay-buffer' nil -- created while another buffer was current, that buffer then
killed -- while the cache still said a hint was displayed, so the refresh kept
finding an unchanged signature and the reader never saw a list while completion
worked. The check is at the predicate, because what matters is whether a redraw
repaints: it must."
  (with-temp-buffer
    (let ((refreshed 0))
      (cl-letf (((symbol-function 'che-input-hint-refresh)
                 (lambda () (setq refreshed (1+ refreshed)))))
        ;; No overlay at all: a hint that was displayed is gone.
        (setq-local che-input-hint--last-model '(:signature (:source test))
                    che-input-hint--overlay nil)
        (che-input-hint-restore-if-lost)
        (should (= 1 refreshed))
        ;; An overlay that belongs to another buffer is not this buffer's hint.
        (let ((elsewhere (generate-new-buffer " *elsewhere*")))
          ;; The first restore cleared the cache, as it should.
          (setq-local che-input-hint--last-model '(:signature (:source test)))
          (setq-local che-input-hint--overlay (make-overlay 1 1 elsewhere))
          (che-input-hint-restore-if-lost)
          (should (= 2 refreshed))
          (kill-buffer elsewhere))
        ;; Nothing is owed: no work.
        (setq-local che-input-hint--last-model nil
                    che-input-hint--overlay nil)
        (che-input-hint-restore-if-lost)
        (should (= 2 refreshed))))))

(ert-deftest che-input-hint-names-candidates-when-the-overlay-lands-nowhere ()
  "An overlay without a position is not a list the reader has."
  (with-temp-buffer
    (set-window-buffer (selected-window) (current-buffer))
    (che-ui--setup-input-area)
    (setq-local che-input-hint-providers nil)
    (che-input-hint-register-provider #'che-ui--command-hint-model t)
    (insert "/s")
    (let ((said nil))
      (cl-letf (((symbol-function 'che-input-hint--placed-p)
                 (lambda (_overlay) nil))
                ((symbol-function 'message)
                 (lambda (format &rest args)
                   (setq said (apply #'format format args)))))
        (che-input-hint-refresh)
        (should said)
        (should (string-match-p "/send" said))))))

(ert-deftest che-input-hint-overlay-survives-being-created ()
  "The hint overlay is placed, and stays placed.

It used to be given `evaporate', which deletes an overlay as soon as it is empty --
and a zero-width overlay is empty by construction.  The overlay was therefore
deleted in the same breath as it was made, the cache still called it displayed, and
a reader saw no list at all while completion worked.  This asserts the property
that was missing: after a refresh the overlay is in this buffer, with a position."
  (with-temp-buffer
    (set-window-buffer (selected-window) (current-buffer))
    (che-ui--setup-input-area)
    (setq-local che-input-hint-providers nil)
    (che-input-hint-register-provider #'che-ui--command-hint-model t)
    (insert "/s")
    (che-input-hint-refresh)
    (should (overlayp che-input-hint--overlay))
    (should (che-input-hint--placed-p che-input-hint--overlay))
    (should (equal (point-max) (overlay-start che-input-hint--overlay)))
    (che-input-hint-clear)))

(ert-deftest che-input-hint-zero-width-overlays-must-not-evaporate ()
  "The Emacs rule the defect came from, so the next reader does not repeat it."
  (with-temp-buffer
    (insert "abcdef")
    (let ((zero (make-overlay 2 2)))
      (overlay-put zero 'evaporate t)
      (should-not (overlay-buffer zero)))
    (let ((wide (make-overlay 1 3)))
      (overlay-put wide 'evaporate t)
      (should (overlay-buffer wide)))))

