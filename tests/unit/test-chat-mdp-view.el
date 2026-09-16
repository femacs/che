;;; test-chat-mdp-view.el --- Visible MDP readings -*- lexical-binding: t; -*-

;;; Commentary:

;; The codec is useful without a UI, but a person needs one command that
;; makes the human and machine readings comparable.

;;; Code:

(require 'ert)
(require 'chat-mdp-view)

(ert-deftest chat-mdp-view-shows-both-readings ()
  "A quoted number and a number must look different to the machine."
  (let ((view (chat-mdp-view-render
               "Some prose.\n\n- count: 28\n- label: \"28\"")))
    (should (string-match-p "MDP Document View" view))
    (should (string-match-p "Some prose" view))
    (should (string-match-p "MDP Machine View" view))
    (should (string-match-p "count: number 28" view))
    (should (string-match-p "label: string \"28\"" view))))

(ert-deftest chat-mdp-view-makes-parse-errors-visible ()
  (let ((view (chat-mdp-view-render "## Orphan")))
    (should (string-match-p "MDP Parse Error" view))
    (should (string-match-p "MDP-E001" view))
    (should (string-match-p "line 1" view))))

(ert-deftest chat-mdp-view-keeps-the-machine-reading-fixed-pitch ()
  (let* ((view (chat-mdp-view-render "- a: 1"))
         (at (string-match "a: number" view))
         (face (get-text-property at 'face view))
         (faces (if (listp face) face (list face))))
    (should (memq 'chat-mdp-view-machine faces))))

(ert-deftest chat-mdp-view-does-not-paint-a-background-panel ()
  (should (eq 'unspecified
              (face-attribute 'chat-mdp-view-machine :background nil nil))))

(ert-deftest chat-mdp-preview-is-an-interactive-command ()
  (should (commandp 'chat-mdp-preview-region)))

(defun chat-mdp-view-test--pipe-columns (text)
  "Return each line's pipe positions in TEXT, measured in display columns."
  (mapcar (lambda (line)
            (let ((columns nil)
                  (index 0))
              (while (< index (length line))
                (when (eq (aref line index) ?|)
                  (push (chat-align-width (substring line 0 index)) columns))
                (setq index (1+ index)))
              (nreverse columns)))
          (split-string text "\n")))

(defun chat-mdp-view-test--cell-widths (columns)
  "Return the widths between consecutive COLUMNS."
  (let ((widths nil))
    (while (cdr columns)
      (push (- (cadr columns) (car columns)) widths)
      (setq columns (cdr columns)))
    (nreverse widths)))

(ert-deftest chat-mdp-the-two-views-align-a-cjk-table-identically ()
  "Both readings of one table agree on where the cells end.

The document view and the machine view are two presentations, so their text is
not equal; their *alignment* is what has to agree, and it only does when both
measure cells by display width.  A table of Chinese cells is where counting
characters instead would show up, one view padded and the other not."
  (let* ((payload (concat "- items:\n\n"
                          "  | 名称 | 说明 |\n"
                          "  | --- | --- |\n"
                          "  | 甲 | 短 |\n"
                          "  | 乙丙 | 较长说明 |\n"))
         (machine (chat-mdp-machine-view (chat-mdp-parse payload)))
         (document (chat-markdown-render payload))
         (machine-rows (seq-remove #'null
                                   (mapcar #'chat-mdp-view-test--cell-widths
                                           (chat-mdp-view-test--pipe-columns
                                            machine))))
         (document-rows (seq-remove #'null
                                    (mapcar #'chat-mdp-view-test--cell-widths
                                            (chat-mdp-view-test--pipe-columns
                                             document)))))
    ;; Each view is aligned within itself...
    (should (cdr machine-rows))
    (should (cdr document-rows))
    (should (= 1 (length (delete-dups (copy-sequence machine-rows)))))
    (should (= 1 (length (delete-dups (copy-sequence document-rows)))))
    ;; ...and the two agree on the width of every cell.
    (should (equal (car machine-rows) (car document-rows)))))

(provide 'test-chat-mdp-view)
;;; test-chat-mdp-view.el ends here
