;;; test-che-markdown.el --- Markdown shown as a document -*- lexical-binding: t; -*-

;;; Commentary:

;; The tests that matter are the ones about the constraint rather than the
;; appearance: markers are hidden and not removed, so what you copy is what
;; the model wrote; the renderer is a function of its input, so the streaming
;; and redraw paths cannot drift; and a construct the prompt asked the model
;; not to use still comes out as itself.
;;
;; Spec 005.

;;; Code:

(require 'ert)
(require 'che-align)
(require 'che-markdown)

(defun test-markdown--visible (rendered)
  "Return what RENDERED shows, dropping what is marked invisible."
  (let ((out nil)
        (pos 0)
        (length (length rendered)))
    (while (< pos length)
      (let ((next (or (next-single-property-change pos 'invisible rendered)
                      length)))
        (unless (get-text-property pos 'invisible rendered)
          (push (substring-no-properties rendered pos next) out))
        (setq pos next)))
    (apply #'concat (nreverse out))))

(defun test-markdown--screen (rendered)
  "Return what RENDERED puts on screen.

Invisible spans dropped and `display' strings substituted, which is the
only measure that means anything for alignment: a separator row's dashes
are wider than its column and are never seen, and a bullet is one
character of text showing as another."
  (let ((out nil)
        (pos 0)
        (length (length rendered)))
    (while (< pos length)
      (let* ((next (min (or (next-single-property-change pos 'invisible
                                                        rendered)
                            length)
                        (or (next-single-property-change pos 'display
                                                        rendered)
                            length)))
             (display (get-text-property pos 'display rendered)))
        (unless (get-text-property pos 'invisible rendered)
          (push (if (stringp display)
                    display
                  (substring-no-properties rendered pos next))
                out))
        (setq pos next)))
    (apply #'concat (nreverse out))))

(defun test-markdown--faces-at (rendered string)
  "Return the faces RENDERED carries where STRING begins."
  (let ((at (string-match (regexp-quote string) rendered)))
    (should at)
    (let ((face (get-text-property at 'face rendered)))
      (if (listp face) face (list face)))))

;; ------------------------------------------------------------------
;; A rendering is a view, never the document
;; ------------------------------------------------------------------

(ert-deftest che-markdown-text-survives-rendering ()
  "Every character of the source is still there afterwards.
This is the whole reason markers are hidden with `invisible' rather than
deleted or displayed away: kill-region and a mouse selection give back the
original Markdown."
  (dolist (source '("A **bold** word."
                    "Some `code` here."
                    "## A heading"
                    "- an item\n- another"
                    "> quoted\n> more"
                    "A [link](http://example.com) inline."
                    "![diagram](https://example.com/diagram.png)"
                    "Setext title\n============"
                    "Press <kbd>RET</kbd> then <br> continue."
                    "Literal \\*stars\\* and footnote[^1]."
                    "~~struck~~ and *slanted*"
                    "1. first\n2. second"
                    "- [ ] todo\n- [x] done"))
    (should (equal source
                   (substring-no-properties
                    (che-markdown-render source))))))

(ert-deftest che-markdown-is-a-function-of-its-input ()
  "Two calls on the same source give the same thing, properties included.
Which is what lets the streaming path and the redraw path produce
identical styling without having to remember to agree: they do not agree,
they have one input."
  (let ((source "## Head\n\nA **bold** thing and `code`.\n\n- one\n- two\n"))
    (should (equal-including-properties
             (che-markdown-render source)
             (che-markdown-render source)))))

(ert-deftest che-markdown-a-channel-face-is-added-to-not-replaced ()
  "Structure inside a channel keeps the channel.
An interim note is italic and the code inside it has to be both."
  (let* ((rendered (che-markdown-render "see `x` now" 'italic))
         (faces (test-markdown--faces-at rendered "x")))
    (should (memq 'italic faces))
    (should (memq 'che-markdown-code faces))))

;; ------------------------------------------------------------------
;; Markers
;; ------------------------------------------------------------------

(ert-deftest che-markdown-emphasis-markers-are-hidden ()
  "Stars and backticks are not on screen; their contents are."
  (should (equal "bold" (test-markdown--visible
                         (che-markdown-render "**bold**"))))
  (should (equal "code" (test-markdown--visible
                         (che-markdown-render "`code`"))))
  (should (equal "both" (test-markdown--visible
                         (che-markdown-render "***both***"))))
  (should (equal "gone" (test-markdown--visible
                         (che-markdown-render "~~gone~~")))))

(ert-deftest che-markdown-emphasis-is-emphasised ()
  "The face matches the marker that was hidden."
  (should (memq 'bold (test-markdown--faces-at
                       (che-markdown-render "**b**") "b")))
  (should (memq 'italic (test-markdown--faces-at
                         (che-markdown-render "*i*") "i")))
  (should (memq 'che-markdown-strike
                (test-markdown--faces-at
                 (che-markdown-render "~~s~~") "s"))))

(ert-deftest che-markdown-a-heading-loses-its-hashes ()
  "Including the space after them, or the line sits one column in."
  (should (equal "Title" (test-markdown--visible
                          (che-markdown-render "## Title"))))
  (should (memq 'che-markdown-heading-1
                (test-markdown--faces-at
                 (che-markdown-render "## Title") "Title"))))

(ert-deftest che-markdown-headings-hide-closing-decoration ()
  (let ((rendered (che-markdown-render "## Title ##")))
    (should (equal "Title" (test-markdown--visible rendered)))
    (should (equal "## Title ##" (substring-no-properties rendered)))))

(ert-deftest che-markdown-setext-headings-do-not-leave-a-blank-line ()
  (let* ((source "Title\n=====\nAfter")
         (rendered (che-markdown-render source)))
    (should (equal "Title\nAfter" (test-markdown--visible rendered)))
    (should (equal source (substring-no-properties rendered)))
    (should (memq 'che-markdown-heading-1
                  (test-markdown--faces-at rendered "Title")))))

(ert-deftest che-markdown-a-link-shows-its-text-only ()
  "The address is hidden but still in the buffer, and reachable."
  (let ((rendered (che-markdown-render "see [docs](http://example.com) x")))
    (should (equal "see docs x" (test-markdown--visible rendered)))
    (should (equal "http://example.com"
                   (get-text-property (string-match "docs" rendered)
                                      'che-markdown-url rendered)))))

(ert-deftest che-markdown-links-are-keyboard-and-mouse-actions ()
  "A link face without a keymap only looks interactive."
  (let* ((rendered (che-markdown-render "[docs](https://example.com)"))
         (at (string-match "docs" rendered)))
    (should (eq che-markdown-link-map
                (get-text-property at 'keymap rendered)))
    (should (eq #'che-markdown-open-link
                (lookup-key che-markdown-link-map (kbd "RET"))))))

(ert-deftest che-markdown-autolinks-hide-only-the-angle-brackets ()
  (let ((rendered (che-markdown-render "<https://example.com/path>")))
    (should (equal "https://example.com/path"
                   (test-markdown--visible rendered)))
    (should (equal "https://example.com/path"
                   (get-text-property (string-match "https" rendered)
                                      'che-markdown-url rendered)))))

(ert-deftest che-markdown-images-are-pure-actionable-resources ()
  "Rendering names an image without fetching, decoding or duplicating it."
  (let* ((source "![diagram](https://example.com/diagram.png)")
         (rendered (che-markdown-render source))
         (resource (get-text-property 0 'che-markdown-resource rendered)))
    (should (equal source (substring-no-properties rendered)))
    (should (equal "▧ diagram" (get-text-property 0 'display rendered)))
    (should (equal 'image (plist-get resource :kind)))
    (should (equal "diagram" (plist-get resource :label)))
    (should (equal "https://example.com/diagram.png"
                   (plist-get resource :source)))
    (should (eq 'markdown (plist-get resource :syntax)))
    (should (eq che-markdown-link-map
                (get-text-property 0 'keymap rendered)))))

(ert-deftest che-markdown-backslash-escapes-win-before-emphasis ()
  (let ((rendered (che-markdown-render "\\*literal\\* and \\|")))
    (should (equal "*literal* and |" (test-markdown--visible rendered)))
    (should-not (memq 'italic
                      (test-markdown--faces-at rendered "literal")))))

(ert-deftest che-markdown-footnotes-are-compact-but-copyable ()
  (let* ((source "Claim[^source].")
         (rendered (che-markdown-render source))
         (at (string-match "source" rendered)))
    (should (equal "Claimsource." (test-markdown--visible rendered)))
    (should (equal source (substring-no-properties rendered)))
    (should (equal "source"
                   (get-text-property at 'che-markdown-footnote rendered)))))

(ert-deftest che-markdown-an-underscore-inside-a-word-is-not-emphasis ()
  "Or every snake_case identifier would come out slanted and truncated."
  (let ((rendered (che-markdown-render "call chat_do_thing now")))
    (should (equal "call chat_do_thing now"
                   (test-markdown--visible rendered)))))

(ert-deftest che-markdown-a-marker-inside-code-is-a-character ()
  "Backticks stop the inline scan; they do not delimit a region to scan."
  (let ((rendered (che-markdown-render "`a **b** c`")))
    (should (equal "a **b** c" (test-markdown--visible rendered)))))

;; ------------------------------------------------------------------
;; Lists
;; ------------------------------------------------------------------

(ert-deftest che-markdown-a-bullet-is-displayed-not-replaced ()
  "The dash is still the text; a round bullet is what shows."
  (let* ((rendered (che-markdown-render "- item"))
         (at (string-match "-" rendered)))
    (should (equal "•" (get-text-property at 'display rendered)))
    (should (equal "- item" (substring-no-properties rendered)))))

(ert-deftest che-markdown-nesting-changes-the-bullet ()
  "Depth is read from the indent, so two levels are told apart."
  (let* ((rendered (che-markdown-render "- top\n  - under")))
    (should (equal "•" (get-text-property (string-match "- top" rendered)
                                          'display rendered)))
    (should (equal "◦" (get-text-property (string-match "- under" rendered)
                                          'display rendered)))))

(ert-deftest che-markdown-a-checkbox-becomes-a-box ()
  (let ((rendered (che-markdown-render "- [ ] todo\n- [x] done")))
    (should (equal "☐" (get-text-property (string-match "\\[ \\]" rendered)
                                          'display rendered)))
    (should (equal "☑" (get-text-property (string-match "\\[x\\]" rendered)
                                          'display rendered)))))

(ert-deftest che-markdown-a-continuation-lines-up-with-the-text ()
  "Hanging indent by `wrap-prefix', which needs no extra package."
  (let* ((rendered (che-markdown-render "- item text"))
         (at (string-match "item" rendered)))
    (should (equal "  " (get-text-property at 'wrap-prefix rendered)))))

;; ------------------------------------------------------------------
;; Tables
;; ------------------------------------------------------------------

(ert-deftest che-markdown-a-chinese-table-lines-up ()
  "Columns measured by `string-width', never by `length'.
Counting characters puts every table containing Chinese out by the number
of Chinese characters in its widest cell."
  (let* ((source "| name | v |\n| --- | --- |\n| 中文名 | 1 |")
         (lines (split-string (test-markdown--screen
                               (che-markdown-render source))
                              "\n"))
         (widths (mapcar #'string-width lines)))
    (should (= 3 (length lines)))
    (should (apply #'= widths))))

(ert-deftest che-markdown-a-padded-table-is-still-markdown ()
  "Padding is the one thing here that changes text, and it is allowed
only because what it produces is a valid, equivalent table.  So the
separator row has to stay dashes: the rule is a `display' property over
them, not text written in their place."
  (let* ((source "| a | b |\n| :-- | --: |\n| 中文 | y |")
         (lines (split-string (substring-no-properties
                               (che-markdown-render source))
                              "\n")))
    (dolist (line lines)
      (should (string-prefix-p "|" line))
      (should (string-suffix-p "|" line)))
    ;; Dashes, and the alignment colons still where they were, since
    ;; dropping those changes what the copied table means.
    (should (string-match-p "\\`| :-+ | -+: |\\'" (nth 1 lines)))))

(ert-deftest che-markdown-a-separator-row-shows-as-a-rule ()
  (let* ((rendered (che-markdown-render "| a |\n| --- |\n| 1 |"))
         (at (string-match "-" rendered)))
    (should (string-match-p "\\`├─+┤\\'"
                            (get-text-property at 'display rendered)))))

(ert-deftest che-markdown-a-table-uses-one-font-metric ()
  "Bold headers and inline code must not move a column boundary.

The arithmetic is in character columns, so every visible table row has
to be fixed-pitch.  Otherwise a logically aligned table still drifts by
pixels as soon as a header is bold or a cell contains inline code.  A
variable-pitch channel face reproduces the transcript conflict: merely
having the table face somewhere in the list is not enough; it must lead."
  (let* ((rendered (che-markdown-render
                    "| field | value |\n| --- | --- |\n| 中文 | `code` |"
                    'variable-pitch))
         (header-faces (test-markdown--faces-at rendered "field"))
         (body-faces (test-markdown--faces-at rendered "中文"))
         (code-faces (test-markdown--faces-at rendered "code")))
    (should (eq 'che-markdown-table-header (car header-faces)))
    (should (eq 'che-markdown-table (car body-faces)))
    (should (eq 'che-markdown-table (car code-faces)))
    (should (memq 'variable-pitch body-faces))))

(ert-deftest che-markdown-document-surfaces-do-not-paint-backgrounds ()
  "Tables and code blocks belong to the buffer, not to white panels."
  (dolist (face '(che-markdown-table che-code-block-face))
    (should (eq 'unspecified (face-attribute face :background nil nil)))))

(ert-deftest che-markdown-table-width-ignores-hidden-inline-markers ()
  "Backticks and link destinations must not pull a border to the left."
  (let* ((source "| kind | value |\n| --- | --- |\n| code | `main` |\n| link | [docs](https://example.com) |")
         (lines (split-string (test-markdown--screen
                               (che-markdown-render source))
                              "\n"))
         (widths (mapcar #'string-width lines)))
    (should (apply #'= widths))))

(ert-deftest che-markdown-table-truncation-keeps-inline-markers-paired ()
  "A narrow cell remains valid Markdown after visible-width truncation."
  (let ((che-markdown-table-max-width 12))
    (let ((source (substring-no-properties
                   (che-markdown-render
                    "| a |\n| --- |\n| `abcdefghijk` |"))))
      (should (string-match-p "`[^`]+…`" source)))))

(ert-deftest che-markdown-table-pipes-display-as-box-borders ()
  "The view gets quiet Unicode borders while the source keeps pipes."
  (let* ((rendered (che-markdown-render "| a | b |\n| - | - |\n| 1 | 2 |"))
         (first-pipe (string-match "|" rendered))
         (inner-pipe (string-match "|" rendered (1+ first-pipe))))
    (should (equal "│ " (get-text-property first-pipe 'display rendered)))
    (should (equal "│" (get-text-property inner-pipe 'display rendered)))
    (should (string-match-p "| a +| b +|"
                            (substring-no-properties rendered)))))

(ert-deftest che-markdown-table-borders-use-absolute-display-columns ()
  "Padding glyphs cannot be trusted to share one pixel metric on macOS."
  (let* ((rendered (che-markdown-render
                    "| field | value |\n| --- | --- |\n| 中文 | `main` |"
                    'variable-pitch))
         (first-inner-pipe (string-match " | " rendered))
         (padding (get-text-property first-inner-pipe 'display rendered))
         (pipe (get-text-property (1+ first-inner-pipe) 'display rendered)))
    (should (equal 'space (car padding)))
    (should (eq :align-to (nth 1 padding)))
    (should (equal 'width (cdr (nth 2 padding))))
    (should (equal "│" pipe))))

(ert-deftest che-markdown-a-wide-table-does-not-run-off-the-side ()
  "It is narrowed to the limit rather than left to overflow unseen."
  (let* ((cell (make-string 60 ?x))
         (source (format "| %s | %s |\n| --- | --- |\n| %s | %s |"
                         cell cell cell cell))
         (screen (test-markdown--screen (che-markdown-render source))))
    (dolist (line (split-string screen "\n"))
      (should (<= (string-width line) che-markdown-table-max-width)))))

(ert-deftest che-markdown-table-pipes-inside-data-do-not-split-columns ()
  "Escaped and code pipes are cell content, not table structure."
  (let* ((source (concat "| kind | value |\n"
                         "| --- | --- |\n"
                         "| escaped | a \\| b |\n"
                         "| code | `x|y` |"))
         (lines (split-string
                 (test-markdown--screen (che-markdown-render source)) "\n")))
    (should (apply #'= (mapcar #'string-width lines)))
    (should (string-match-p "a | b" (nth 2 lines)))
    (should (string-match-p "x|y" (nth 3 lines)))))

;; ------------------------------------------------------------------
;; Code blocks
;; ------------------------------------------------------------------

(ert-deftest che-markdown-a-closed-block-gets-its-language ()
  "Keywords, strings and comments each take their own face."
  (let* ((source "```elisp\n(defun f () \"s\") ; c\n```")
         (rendered (che-markdown-render source))
         (defun-faces (test-markdown--faces-at rendered "defun"))
         (string-faces (test-markdown--faces-at rendered "\"s\""))
         (comment-faces (test-markdown--faces-at rendered ";")))
    ;; The block face is underneath, so the block keeps its pitch and
    ;; background while the mode's faces sit on top.
    (should (memq 'che-code-block-face defun-faces))
    (should (memq 'font-lock-keyword-face defun-faces))
    (should (memq 'font-lock-doc-face string-faces))
    (should (memq 'font-lock-comment-delimiter-face comment-faces))))

(ert-deftest che-markdown-an-open-block-is-not-coloured ()
  "What is arriving is incomplete code: font-lock over it would both fail
and be wasted, since it is about to change."
  (let* ((rendered (che-markdown-render "```elisp\n(defun f ("))
         (faces (test-markdown--faces-at rendered "defun")))
    (should (memq 'che-code-block-face faces))
    (should-not (memq 'font-lock-keyword-face faces))))

(ert-deftest che-markdown-a-fence-becomes-a-labelled-code-rail ()
  "Backticks remain copyable but no longer dominate the document view."
  (let* ((source "```elisp\n(message \"hi\")\n```")
         (rendered (che-markdown-render source))
         (open (string-match "```elisp" rendered))
         (body (string-match "(message" rendered))
         (close (string-match "```" rendered (1+ open))))
    (should (equal "┌ elisp" (get-text-property open 'display rendered)))
    (should (equal "│ " (substring-no-properties
                          (get-text-property body 'line-prefix rendered))))
    (should (equal "└" (get-text-property close 'display rendered)))
    (should (equal source (substring-no-properties rendered)))))

(ert-deftest che-markdown-a-blockquote-keeps-a-visible-rail ()
  (let* ((source "> quoted")
         (rendered (che-markdown-render source))
         (marker (string-match "> " rendered)))
    (should (equal "▎ " (get-text-property marker 'display rendered)))
    (should (equal source (substring-no-properties rendered)))))

(ert-deftest che-markdown-an-unknown-language-loads-nothing ()
  "A code block must not be able to decide which package gets loaded."
  (should-not (che-markdown--code-mode "definitely-not-a-language"))
  (should-not (che-markdown--code-mode ""))
  ;; And a tag in the table resolves without interning whatever was written.
  (should (eq 'emacs-lisp-mode (che-markdown--code-mode "elisp"))))

(ert-deftest che-markdown-a-mode-that-fails-loses-only-its-block ()
  "One bad block takes the plain face; the rest of the answer is drawn."
  ;; Failing inside the colouring, not instead of it: what is being tested
  ;; is the `condition-case' that wraps it.
  (cl-letf (((symbol-function 'font-lock-ensure)
             (lambda (&rest _) (error "this mode cannot"))))
    (clrhash che-markdown--fontify-cache)
    (let ((rendered (che-markdown-render
                     "```elisp\n(f)\n```\n\nAfter **it**.")))
      (should (memq 'che-code-block-face
                    (test-markdown--faces-at rendered "(f)")))
      (should (memq 'bold (test-markdown--faces-at rendered "it"))))))

(ert-deftest che-markdown-a-block-is-coloured-once-however-often-drawn ()
  "A block is re-rendered on every piece that arrives, and font-lock is
the expensive part of doing so."
  (clrhash che-markdown--fontify-cache)
  (let ((runs 0))
    (cl-letf* ((original (symbol-function 'che-markdown--fontify-with))
               ((symbol-function 'che-markdown--fontify-with)
                (lambda (&rest args)
                  (setq runs (1+ runs))
                  (apply original args))))
      (dotimes (_ 5)
        (che-markdown-render "```elisp\n(defun f ())\n```"))
      (should (= 1 runs)))))

;; ------------------------------------------------------------------
;; Outside the subset
;; ------------------------------------------------------------------

(ert-deftest che-markdown-unsupported-syntax-is-still-shown ()
  "The prompt narrows the subset to improve display; it is not a premise
the renderer relies on.  Anything outside it lands as itself."
  (dolist (source '("<div class=\"x\">raw</div>"
                    "$x^2 + y$"
                    "[label][reference]\n\n[reference]: https://example.com"
                    "An &unresolved; entity"))
    (let ((rendered (che-markdown-render source)))
      (should (equal source (substring-no-properties rendered)))
      (should (stringp rendered)))))

(ert-deftest che-markdown-safe-html-keeps-semantics-without-running-html ()
  (let* ((source "Press <kbd>RET</kbd>, <mark>carefully</mark>.<br>Now")
         (rendered (che-markdown-render source)))
    (should (equal source (substring-no-properties rendered)))
    (should (equal "Press RET, carefully.\nNow"
                   (test-markdown--screen rendered)))
    (should (memq 'che-markdown-kbd
                  (test-markdown--faces-at rendered "RET")))
    (should (memq 'che-markdown-mark
                  (test-markdown--faces-at rendered "carefully")))))

(ert-deftest che-markdown-html-links-use-the-same-action-surface ()
  (let* ((source "Read <a class='doc' href=\"https://example.com\"><strong>docs</strong></a>.")
         (rendered (che-markdown-render source))
         (position (string-match "docs" rendered)))
    (should (equal source (substring-no-properties rendered)))
    (should (equal "Read docs." (test-markdown--visible rendered)))
    (should (equal "https://example.com"
                   (get-text-property position 'che-markdown-url rendered)))
    (should (keymapp (get-text-property position 'keymap rendered)))
    (should (memq 'bold (test-markdown--faces-at rendered "docs")))))

(ert-deftest che-markdown-html-images-become-inert-resource-nodes ()
  (let* ((source "<img src='file:///tmp/chart.png' alt='chart'>")
         (rendered (che-markdown-render source))
         (resource (get-text-property 0 'che-markdown-resource rendered)))
    (should (equal source (substring-no-properties rendered)))
    (should (equal "▧ chart" (test-markdown--screen rendered)))
    (should (equal '(:kind image :source "file:///tmp/chart.png"
                     :label "chart" :syntax html)
                   resource))))

(ert-deftest che-markdown-unknown-html-stays-visible-and-dim ()
  (let* ((source "<widget action=\"run\">unsafe</widget>")
         (rendered (che-markdown-render source)))
    (should (equal source (test-markdown--visible rendered)))
    (should (memq 'che-markdown-html
                  (test-markdown--faces-at rendered "widget")))))

(ert-deftest che-markdown-a-lone-marker-does-not-eat-the-rest ()
  "An unclosed construct must not take the text after it with it."
  (dolist (source '("an ** unclosed"
                    "a ` dangling tick"
                    "a [broken](link"
                    "~~ half"))
    (should (equal source
                   (substring-no-properties
                    (che-markdown-render source))))))

(ert-deftest che-markdown-many-inline-links-render-in-one-pass ()
  "A dense line must not search its full remainder once per link."
  (let* ((count 2000)
         (source (mapconcat
                  (lambda (index)
                    (format "[item-%d](https://example.com/%d)" index index))
                  (number-sequence 1 count) " "))
         (rendered (che-markdown-render source)))
    (should (equal source (substring-no-properties rendered)))
    (should (= count
               (let ((position 0)
                     (links 0))
                 (while (setq position
                              (text-property-not-all
                               position (length rendered)
                               'che-markdown-url nil rendered))
                   (setq links (1+ links)
                         position (or (next-single-property-change
                                       position 'che-markdown-url rendered)
                                      (length rendered))))
                 links)))))

;; ------------------------------------------------------------------
;; Streaming
;; ------------------------------------------------------------------

(ert-deftest che-markdown-a-stable-prefix-ends-at-the-last-finished-block ()
  "What is stable is re-rendered once; what is not is re-rendered as it
changes, which is what keeps a piece's cost proportional to the tail."
  ;; A paragraph followed by a blank line is done; the one after is not.
  (let ((source "done paragraph\n\nstill going"))
    (should (= (length "done paragraph\n\n")
               (che-markdown-stable-prefix-length source))))
  ;; An open fence is never stable, however much is inside it.
  (let ((source "text\n\n```elisp\n(a)\n(b)\n"))
    (should (= (length "text\n\n")
               (che-markdown-stable-prefix-length source))))
  ;; Closed, it is.
  (let ((source "```elisp\n(a)\n```\nafter"))
    (should (= (length "```elisp\n(a)\n```\n")
               (che-markdown-stable-prefix-length source)))))

(ert-deftest che-markdown-a-complete-setext-heading-is-stable ()
  (let ((source "Title\n=====\nnext"))
    (should (= (length "Title\n=====\n")
               (che-markdown-stable-prefix-length source)))))

(ert-deftest che-markdown-nothing-finished-means-no-stable-prefix ()
  (should (= 0 (che-markdown-stable-prefix-length "first words")))
  (should (= 0 (che-markdown-stable-prefix-length ""))))

(ert-deftest che-markdown-a-stable-prefix-never-exceeds-its-source ()
  "It indexes the source, so it has to be a valid index into it."
  (dolist (source '("" "a" "a\n" "\n\n" "```\n" "- x\n\n" "| a |\n"))
    (let ((stable (che-markdown-stable-prefix-length source)))
      (should (<= 0 stable (length source)))
      (should (stringp (substring source 0 stable))))))

(ert-deftest che-markdown-a-long-live-tail-keeps-inline-emphasis ()
  "Streaming degradation must not expose emphasis markers mid-answer."
  (let* ((che-markdown-streaming-tail-max-chars 20)
         (source (concat (make-string 30 ?x) "\n\n**现状诊断**：继续"))
         (rendered (che-markdown-render-tail source)))
    (should (equal source (substring-no-properties rendered)))
    (should (memq 'bold (test-markdown--faces-at rendered "现状诊断")))
    (should (equal (concat (make-string 30 ?x) "\n\n现状诊断：继续")
                   (test-markdown--visible rendered)))))

;; ------------------------------------------------------------------
;; Where it sits, and what it may call
;; ------------------------------------------------------------------

(defun test-markdown--source (relative)
  "Return the text of RELATIVE within the repository."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name
      relative
      (locate-dominating-file
       (or load-file-name buffer-file-name default-directory)
       "che.el")))
    (buffer-string)))

(ert-deftest che-markdown-lives-in-core-and-stays-there ()
  "It computes styling without touching a buffer or a window, which is
why it can be in core -- and it has to be, because the MDP codec needs
its column alignment and a protocol module depending on the display
layer would point the dependency the wrong way."
  (let ((source (test-markdown--source "lisp/core/che-markdown.el")))
    (should (string-match-p "(require 'che-align)" source))
    (should-not (string-match-p "(require 'che-ui" source))
    (should-not (string-match-p "(require 'che-transcript)" source))))

(ert-deftest che-markdown-nothing-on-the-render-path-blocks ()
  "The renderer runs in the main loop, so it must not stop it.
Spec 004's constraint, still applying here."
  (let ((source (test-markdown--source "lisp/core/che-markdown.el")))
    (dolist (call '("sit-for" "sleep-for" "accept-process-output"
                    "call-process" "start-process" "url-retrieve"))
      (should-not (string-match-p (concat "(" (regexp-quote call) "[ )]")
                                  source)))))

(ert-deftest che-markdown-hiding-is-never-deletion ()
  "Asserted about the source as well as the behaviour, because this is
the constraint the whole module rests on and there is no way to notice
its loss except by losing text."
  (let ((source (test-markdown--source "lisp/core/che-markdown.el")))
    (should-not (string-match-p "delete-region" source))
    (should-not (string-match-p "'display \"\"" source))))

;; ------------------------------------------------------------------
;; Alignment, the shared one
;; ------------------------------------------------------------------

(ert-deftest che-align-columns-are-measured-on-screen ()
  (should (equal '(6 1) (che-align-column-widths
                         '(("name" "v") ("中文名" "1")))))
  (should (equal "中文  " (che-align-pad "中文" 6)))
  (should (equal "  中文" (che-align-pad "中文" 6 'right))))

(ert-deftest che-align-padding-never-shortens ()
  "A cell over its column is a column that is too narrow, not a cell to
truncate: padding must not lose data to make a table pretty."
  (should (equal "long" (che-align-pad "long" 2))))

(ert-deftest che-align-truncation-counts-columns-not-characters ()
  "A cut counted in characters lands a column over when the last one
taken is double width."
  (should (equal "中…" (che-align-truncate "中文名字" 4)))
  (should (<= (string-width (che-align-truncate "中文名字" 5)) 5))
  (should (equal "abc" (che-align-truncate "abc" 5))))

(ert-deftest che-align-a-ragged-row-does-not-constrain-what-it-lacks ()
  "So that a malformed table is laid out rather than refused."
  (should (equal '(3 2) (che-align-column-widths '(("abc") ("a" "bc"))))))

(ert-deftest che-align-fitting-keeps-columns-and-the-existing-proportions ()
  (should (equal '(10 5) (che-align-fit-widths '(20 10) 22 7)))
  (should (equal '(4 2) (che-align-fit-widths '(4 2) 22 7)))
  (should (equal '(3 3) (che-align-fit-widths '(20 1) 10 4))))

(provide 'test-che-markdown)
;;; test-che-markdown.el ends here
