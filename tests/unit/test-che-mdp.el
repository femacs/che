;;; test-che-mdp.el --- Reading and writing MDP -*- lexical-binding: t; -*-

;;; Commentary:

;; The test that matters most is the one about fenced blocks: a payload has
;; to be able to contain an example of itself, because that is what lets a
;; model paste a sample into a reply without the sample becoming data.
;;
;; The second is the round trip, which is where representing `false', `[]',
;; `null' and `{}' all as `nil' would show up -- the reason those are four
;; distinct values here and not one.
;;
;; Spec 006, against the protocol specification's own worked example.

;;; Code:

(require 'ert)
(require 'che-mdp)

(defconst test-mdp--flat-payload
  "- mdp: \"1.0\"
- type: response
- id: task-20260721-001
- status: success

# User

本次任务的用户主数据。**注意：Agent 收到后需先校验 region。**

- name: 张三
- age: 28
- region: cn-hangzhou
- vip: true
- balance: 128.5
- avatar: null
- nickname: \"123\"

## Address

收货地址，仅当需要物流时使用。

- province: 浙江
- city: 杭州

# Orders

近 30 天订单，按创建时间倒序。amount 单位为分。

| order_id | amount | status | created_at |
| -------- | ------ | ------ | ---------- |
| A-1001   | 9900   | paid   | 2026-07-01 |
| A-1002   | 300    | refund | 2026-07-03 |

# OrderSummary

- total: 2
- refunded: 1
"
  "The worked example from the protocol specification, §9.1.")

;; ------------------------------------------------------------------
;; The whole of it
;; ------------------------------------------------------------------

(ert-deftest che-mdp-the-specifications-own-example-parses ()
  "Field order is kept, prose is ignored, and types come out as declared."
  (let ((value (che-mdp-parse test-mdp--flat-payload)))
    (should-not (che-mdp-error-p value))
    (should (equal '("mdp" "type" "id" "status" "User" "Orders"
                     "OrderSummary")
                   (mapcar #'car value)))
    (should (equal "1.0" (cdr (assoc "mdp" value))))
    (let ((user (cdr (assoc "User" value))))
      (should (equal "张三" (cdr (assoc "name" user))))
      (should (equal 28 (cdr (assoc "age" user))))
      (should (eq t (cdr (assoc "vip" user))))
      (should (equal 128.5 (cdr (assoc "balance" user))))
      (should (eq :null (cdr (assoc "avatar" user))))
      ;; Quoted, so a string that looks like a number stays a string.
      (should (equal "123" (cdr (assoc "nickname" user))))
      ;; A second-level heading is a field of the section it sits in.
      (should (equal '(("province" . "浙江") ("city" . "杭州"))
                     (cdr (assoc "Address" user)))))
    (should (equal '((("order_id" . "A-1001") ("amount" . 9900)
                      ("status" . "paid") ("created_at" . "2026-07-01"))
                     (("order_id" . "A-1002") ("amount" . 300)
                      ("status" . "refund") ("created_at" . "2026-07-03")))
                   (cdr (assoc "Orders" value))))))

;; ------------------------------------------------------------------
;; Comments
;; ------------------------------------------------------------------

(ert-deftest che-mdp-a-fenced-block-is-skipped-whole ()
  "Even when it contains whitelist syntax.
This is the rule that decides whether a model can paste an example of a
payload into a payload."
  (let ((value (che-mdp-parse "- real: 1

```markdown
- fake: 2

# NotASection

| a | b |
| - | - |
| 1 | 2 |
```

- also-real: 3")))
    (should (equal '(("real" . 1) ("also-real" . 3)) value))))

(ert-deftest che-mdp-a-tilde-fence-is-skipped-too ()
  (should (equal '(("a" . 1))
                 (che-mdp-parse "- a: 1\n~~~\n- b: 2\n~~~"))))

(ert-deftest che-mdp-prose-cannot-affect-the-result ()
  "Which is the whole reason for preferring this to JSON: the apology a
model puts in front of its answer is allowed to be there."
  (let ((with-prose "Sure, here is what you asked for.

### Some notes

I checked the *thing* and it looked `fine`. See [docs](http://x).

> A quoted aside.

1. an ordered item
* a starred item
- a plain remark
- key:value

---

<!-- an html comment -->

- a: 1
"))
    (should (equal '(("a" . 1)) (che-mdp-parse with-prose)))))

(ert-deftest che-mdp-comments-do-not-break-a-nesting ()
  "Blank lines and prose between nested fields leave the nesting alone."
  (should (equal '(("outer" . (("inner" . 1) ("other" . 2))))
                 (che-mdp-parse "- outer:

  Some prose in the middle.

  - inner: 1

  ### A heading that is a comment

  - other: 2"))))

;; ------------------------------------------------------------------
;; Types
;; ------------------------------------------------------------------

(ert-deftest che-mdp-the-type-ladder-is-in-order ()
  (should (equal "001" (che-mdp--infer "\"001\"")))
  (should (equal 42 (che-mdp--infer "42")))
  (should (equal -3.14 (che-mdp--infer "-3.14")))
  (should (eq t (che-mdp--infer "true")))
  (should (eq :false (che-mdp--infer "false")))
  (should (eq :null (che-mdp--infer "null")))
  (should (eq :null (che-mdp--infer "")))
  (should (eq :empty-object (che-mdp--infer "{}")))
  (should (eq nil (che-mdp--infer "[]")))
  (should (equal "2026-07-21" (che-mdp--infer "2026-07-21"))))

(ert-deftest che-mdp-a-literal-is-only-a-literal-in-lowercase ()
  "Or `NULL', a perfectly good identifier, would become an absent value."
  (should (equal "True" (che-mdp--infer "True")))
  (should (equal "NULL" (che-mdp--infer "NULL")))
  (should (equal "FALSE" (che-mdp--infer "FALSE"))))

(ert-deftest che-mdp-what-does-not-match-the-number-grammar-is-a-string ()
  "So a zero-padded identifier stays an identifier."
  (dolist (text '("001" "+5" ".5" "1." "1e" "0x10"))
    (should (equal text (che-mdp--infer text)))))

(ert-deftest che-mdp-an-unclosed-quote-is-its-own-text ()
  "The only reading that loses nothing."
  (should (equal "\"abc" (che-mdp--infer "\"abc"))))

(ert-deftest che-mdp-the-five-escapes-resolve-and-the-rest-do-not ()
  (should (equal "a\"b" (che-mdp--infer "\"a\\\"b\"")))
  (should (equal "a\nb" (che-mdp--infer "\"a\\nb\"")))
  (should (equal "a\tb" (che-mdp--infer "\"a\\tb\"")))
  (should (equal "a\\b" (che-mdp--infer "\"a\\\\b\"")))
  ;; Anything else keeps both characters: refusing it would be brittle
  ;; over a Windows path and resolving it would invent an escape.
  (should (equal "C:\\dir" (che-mdp--infer "\"C:\\dir\""))))

(ert-deftest che-mdp-a-quoted-string-keeps-its-spaces ()
  (should (equal "  padded  " (che-mdp--infer "\"  padded  \""))))

;; ------------------------------------------------------------------
;; Tables
;; ------------------------------------------------------------------

(ert-deftest che-mdp-a-single-column-table-is-an-array-of-scalars ()
  "The header names the column; it is not data."
  (should (equal '(("Section" . (("tags" . ("a" "b" 3)))))
                 (che-mdp-parse "# Section

- tags:
  | tag |
  | --- |
  | a   |
  | b   |
  | 3   |"))))

(ert-deftest che-mdp-an-empty-cell-means-the-key-is-absent ()
  "Not that its value is null: `null' has to be written."
  (let* ((value (che-mdp-parse "# S

| a | b |
| - | - |
| 1 |   |
| 2 | null |"))
         (rows (cdr (assoc "S" value))))
    (should (equal '(("a" . 1)) (nth 0 rows)))
    (should (equal '(("a" . 2) ("b" . :null)) (nth 1 rows)))))

(ert-deftest che-mdp-a-cell-is-not-interpreted-as-markdown ()
  (let* ((value (che-mdp-parse "# S

| a |
| - |
| `x` |"))
         (rows (cdr (assoc "S" value))))
    (should (equal '("`x`") rows))))

(ert-deftest che-mdp-an-escaped-pipe-is-a-pipe ()
  (should (equal '("a|b") (cdr (assoc "S" (che-mdp-parse "# S

| x |
| - |
| a\\|b |"))))))

(ert-deftest che-mdp-a-table-with-no-rows-is-an-empty-array ()
  (should (equal '(("S" . nil))
                 (che-mdp-parse "# S\n\n| a | b |\n| - | - |"))))

;; ------------------------------------------------------------------
;; Element markers
;; ------------------------------------------------------------------

(ert-deftest che-mdp-element-markers-make-an-array-of-objects ()
  (should (equal '(("methods" . ((("name" . "searchRooms"))
                                 (("name" . "makeReservation")))))
                 (che-mdp-parse "# methods

- :
  - name: searchRooms
- :
  - name: makeReservation"))))

(ert-deftest che-mdp-an-inline-element-is-a-scalar ()
  "Scalars and objects mixing in one sequence is the only way the format
has of expressing a heterogeneous array."
  (let ((value (che-mdp-parse "# items

- : 1
- :
  - k: v
- : \"two\"")))
    (should (equal '(1 (("k" . "v")) "two") (cdr (assoc "items" value))))))

(ert-deftest che-mdp-one-element-marker-is-an-array-of-one ()
  "Distinguishable from a single object, which is the point of having it."
  (should (equal '(("a" . ((("k" . 1)))))
                 (che-mdp-parse "# a\n\n- :\n  - k: 1"))))

;; ------------------------------------------------------------------
;; Containers
;; ------------------------------------------------------------------

(ert-deftest che-mdp-a-container-with-nothing-under-it-is-null ()
  (should (equal '(("a" . :null) ("b" . 1))
                 (che-mdp-parse "- a:\n- b: 1")))
  (should (equal '(("a" . :null)) (che-mdp-parse "- a:"))))

(ert-deftest che-mdp-a-section-with-nothing-in-it-is-an-empty-object ()
  "Where a container with nothing is null.  The difference is in the
specification, and it is why an empty object needs a keyword of its own:
an empty alist is `nil' too."
  (should (equal '(("S" . :empty-object)) (che-mdp-parse "# S"))))

(ert-deftest che-mdp-nesting-goes-as-deep-as-it-is-written ()
  (should (equal '(("a" . (("b" . (("c" . 1))))))
                 (che-mdp-parse "- a:\n  - b:\n    - c: 1"))))

;; ------------------------------------------------------------------
;; Errors
;; ------------------------------------------------------------------

(defun test-mdp--code (text)
  "Return the error code parsing TEXT reports, or nil."
  (let ((value (che-mdp-parse text)))
    (and (che-mdp-error-p value) (che-mdp-error-code value))))

(defun test-mdp--line (text)
  "Return the line parsing TEXT blames."
  (che-mdp-error-line (che-mdp-parse text)))

(ert-deftest che-mdp-every-illegal-construction-has-a-code ()
  "And a line number, because what a rejection is for is telling the
model which line to correct."
  ;; A level-two heading before any level-one heading.
  (should (eq 'MDP-E001 (test-mdp--code "## Orphan")))
  ;; Object content and a table in the same place.
  (should (eq 'MDP-E002 (test-mdp--code "# S\n\n- a: 1\n\n| x |\n| - |")))
  ;; The same key twice in one object.
  (should (eq 'MDP-E003 (test-mdp--code "- a: 1\n- a: 2")))
  ;; A row with the wrong number of cells.
  (should (eq 'MDP-E004 (test-mdp--code "# S\n\n| a | b |\n| - | - |\n| 1 |")))
  ;; An empty or repeated header cell.
  (should (eq 'MDP-E005 (test-mdp--code "# S\n\n| a | a |\n| - | - |")))
  (should (eq 'MDP-E005 (test-mdp--code "# S\n\n| a |  |\n| - | - |")))
  ;; A bare table in the preamble has no section to be the value of.
  (should (eq 'MDP-E006 (test-mdp--code "| a |\n| - |\n| 1 |")))
  ;; An element marker at the root has neither a section nor a container.
  (should (eq 'MDP-E006 (test-mdp--code "- :\n  - a: 1")))
  ;; An empty heading.
  (should (eq 'MDP-E007 (test-mdp--code "#")))
  (should (eq 'MDP-E007 (test-mdp--code "##   ")))
  ;; A tab indent, a skipped level, and depth under a leaf.
  (should (eq 'MDP-E009 (test-mdp--code "- a:\n\t- b: 1")))
  (should (eq 'MDP-E009 (test-mdp--code "- a:\n    - b: 1")))
  (should (eq 'MDP-E009 (test-mdp--code "- a: 1\n  - b: 2"))))

(ert-deftest che-mdp-an-error-blames-the-right-line ()
  (should (= 4 (test-mdp--line "- a: 1\n\nprose\n- a: 2")))
  (should (= 1 (test-mdp--line "## Orphan"))))

(ert-deftest che-mdp-an-error-says-what-it-means ()
  (let ((message (che-mdp-error-message (che-mdp-parse "## Orphan"))))
    (should (string-match-p "MDP-E001" message))
    (should (string-match-p "line 1" message))
    (should (string-match-p "level-one" message))))

(ert-deftest che-mdp-rejects-input-beyond-its-character-budget ()
  "Model output cannot turn one parse into an unbounded allocation."
  (let ((che-mdp-max-input-chars 8))
    (should (eq 'MDP-E010 (test-mdp--code "- a: 1234")))
    (should (= 1 (test-mdp--line "- a: 1234")))))

(ert-deftest che-mdp-rejects-nesting-beyond-its-depth-budget ()
  (let ((che-mdp-max-depth 1)
        (text "- a:\n  - b:\n    - c: 1"))
    (should (eq 'MDP-E010 (test-mdp--code text)))
    (should (= 3 (test-mdp--line text)))))

(ert-deftest che-mdp-many-distinct-fields-keep-their-order ()
  "Duplicate detection stays linear as the object grows."
  (let* ((count 1500)
         (text (mapconcat (lambda (index)
                            (format "- key-%04d: %d" index index))
                          (number-sequence 0 (1- count)) "\n"))
         (value (che-mdp-parse text)))
    (should-not (che-mdp-error-p value))
    (should (= count (length value)))
    (should (equal "key-0000" (caar value)))
    (should (equal "key-1499" (car (car (last value)))))))

;; ------------------------------------------------------------------
;; Round trip
;; ------------------------------------------------------------------

(ert-deftest che-mdp-encoding-then-parsing-gives-the-value-back ()
  "Where representing `false', `[]', `null' and `{}' as `nil' would show
up: the encoder would not know which of the four to write."
  (dolist (value '((("a" . 1))
                   (("a" . "text"))
                   (("a" . t) ("b" . :false))
                   (("a" . :null) ("b" . :empty-object) ("c" . nil))
                   (("a" . (("b" . (("c" . 1))))))
                   (("a" . (1 2 3)))
                   (("a" . ((("k" . 1)) (("k" . 2)))))
                   (("a" . (1 (("k" . "v")) "two")))
                   (("n" . 128.5) ("m" . -3))
                   (("quoted" . "123") ("literal" . "true"))
                   (("padded" . "  spaces  ") ("empty" . ""))
                   (("multi" . "a\nb") ("tabbed" . "a\tb"))
                   (("cjk" . "张三"))))
    (let ((text (che-mdp-encode value)))
      (should (equal value (che-mdp-parse text))))))

(ert-deftest che-mdp-a-round-trip-of-the-worked-example-holds ()
  "Values, not text: comments are dropped when parsing and no encoder
can put them back."
  (let ((value (che-mdp-parse test-mdp--flat-payload)))
    (should (equal value (che-mdp-parse (che-mdp-encode value))))))

(ert-deftest che-mdp-the-canonical-form-is-what-is-written ()
  "One space after the dash and after the colon, two spaces per level,
and a container line ending at its colon."
  (should (equal "- a: 1\n- b:\n  - c: 2\n"
                 (che-mdp-encode '(("a" . 1) ("b" . (("c" . 2)))))))
  (should (equal "- a:\n  - : 1\n  - : 2\n"
                 (che-mdp-encode '(("a" . (1 2)))))))

(ert-deftest che-mdp-a-string-is-quoted-only-when-it-has-to-be ()
  "A payload where every string is quoted is harder to read, and being
easy to read is the entire point of the format."
  (should (equal "- a: hello world\n"
                 (che-mdp-encode '(("a" . "hello world")))))
  (should (equal "- a: \"123\"\n" (che-mdp-encode '(("a" . "123")))))
  (should (equal "- a: \"true\"\n" (che-mdp-encode '(("a" . "true")))))
  (should (equal "- a: \"\"\n" (che-mdp-encode '(("a" . ""))))))

(ert-deftest che-mdp-a-document-is-an-object ()
  (should-error (che-mdp-encode '(1 2 3)))
  (should-error (che-mdp-encode "text")))

(ert-deftest che-mdp-structured-tool-results-normalize-to-canonical-mdp ()
  "Elisp tool values become the same bounded representation models parse."
  (let* ((encoded
          (che-mdp-encode-tool-result
           '(:status opened
             :path "src/main.el"
             :location (:line 7 :column 3)
             :edits ((:path "a.el" :changed t)
                     (:path "b.el" :changed :json-false)))))
         (parsed (che-mdp-parse encoded)))
    (should encoded)
    (should
     (equal
      '(("status" . "opened")
        ("path" . "src/main.el")
        ("location" . (("line" . 7) ("column" . 3)))
        ("edits" . ((("path" . "a.el") ("changed" . t))
                     (("path" . "b.el") ("changed" . :false)))))
      parsed))
    (should (equal encoded (che-mdp-encode parsed)))))

(ert-deftest che-mdp-structured-tool-result-rejects-duplicate-object-keys ()
  (should-not
   (che-mdp-encode-tool-result
    '(("status" . "first") ("status" . "second")))))

(ert-deftest che-mdp-structured-tool-result-keeps-symbol-lists-as-arrays ()
  (should
   (equal '(("result" . ("pending" "complete")))
          (che-mdp-parse
           (che-mdp-encode-tool-result '(pending complete))))))

(ert-deftest che-mdp-structured-tool-result-hash-order-is-deterministic ()
  (let ((left (make-hash-table :test 'equal))
        (right (make-hash-table :test 'equal)))
    (puthash "z" 1 left)
    (puthash "a" 2 left)
    (puthash "a" 2 right)
    (puthash "z" 1 right)
    (should (equal (che-mdp-encode-tool-result left)
                   (che-mdp-encode-tool-result right)))
    (should (equal '("a" "z")
                   (mapcar #'car
                           (che-mdp-parse
                            (che-mdp-encode-tool-result left)))))))

(ert-deftest che-mdp-tool-result-encoding-is-bounded-and-structured-only ()
  (should-not (che-mdp-encode-tool-result "plain text"))
  (let ((cycle (list :status "loop")))
    (setq cycle (nconc cycle (list :self cycle)))
    (should-not (che-mdp-encode-tool-result cycle))))

;; ------------------------------------------------------------------
;; The machine view
;; ------------------------------------------------------------------

(ert-deftest che-mdp-the-machine-view-shows-what-was-extracted ()
  "Rendered from the parsed value, so it shows what a program will read.
A payload that reads correctly to a person while parsing one field short
has no other symptom."
  (let ((view (che-mdp-machine-view
               (che-mdp-parse "- a: 28\n- b: \"28\"\n- c: true"))))
    ;; The one thing a document renderer cannot show: which 28 is a number.
    (should (string-match-p "a: number 28" view))
    (should (string-match-p "b: string \"28\"" view))
    (should (string-match-p "c: boolean true" view))))

(ert-deftest che-mdp-a-uniform-array-is-shown-as-an-aligned-table ()
  "Aligned by `che-align', the same one the document view uses."
  (let* ((value (che-mdp-parse "# S

| name | n |
| ---- | - |
| 中文名  | 1 |
| ab   | 22 |"))
         (view (che-mdp-machine-view value))
         (rows (seq-filter (lambda (line) (string-prefix-p "  |" line))
                           (split-string view "\n"))))
    (should (= 3 (length rows)))
    (should (apply #'= (mapcar #'string-width rows)))))

(ert-deftest che-mdp-a-wide-machine-table-fits-its-display-budget ()
  "Long tool payloads stay inspectable beside the chat transcript."
  (let* ((che-mdp-machine-table-max-width 36)
         (value '(("S" . ((("name" . "a very long display name")
                            ("result" . "a result that is also long"))))))
         (view (che-mdp-machine-view value))
         (rows (seq-filter (lambda (line) (string-prefix-p "  |" line))
                           (split-string view "\n"))))
    (should (= 2 (length rows)))
    (should (seq-every-p
             (lambda (row)
               (<= (string-width row) che-mdp-machine-table-max-width))
             rows))
    (should (seq-some (lambda (row) (string-match-p "…" row)) rows))))

(ert-deftest che-mdp-a-heterogeneous-array-is-shown-element-by-element ()
  "Rather than forced into columns it does not have."
  (let ((view (che-mdp-machine-view
               (che-mdp-parse "# items\n\n- : 1\n- :\n  - k: v"))))
    (should (string-match-p "\\[0\\]: number 1" view))
    (should (string-match-p "\\[1\\]:" view))))

(ert-deftest che-mdp-annotating-plays-down-what-was-skipped ()
  "The other half of what a document renderer cannot do without a parse
result: it sees Markdown syntax and cannot tell structure from prose."
  (let* ((text "Some prose.\n- a: 1")
         (annotated (che-mdp-annotate text)))
    (should (equal 'che-mdp-comment
                   (get-text-property 0 'face annotated)))
    (should-not (get-text-property (string-match "- a" annotated)
                                   'face annotated))))

(ert-deftest che-mdp-annotating-many-lines-keeps-structural-lines-clear ()
  (let* ((prose (mapconcat (lambda (index) (format "note %d" index))
                            (number-sequence 1 1200) "\n"))
         (text (concat prose "\n- answer: 42"))
         (annotated (che-mdp-annotate text))
         (answer (string-match "- answer" annotated)))
    (should (eq 'che-mdp-comment (get-text-property 0 'face annotated)))
    (should-not (get-text-property answer 'face annotated))))

;; ------------------------------------------------------------------
;; Independence
;; ------------------------------------------------------------------

(ert-deftest che-mdp-does-not-depend-on-the-renderer ()
  "Asserted about the source, since by the time a whole suite has run
everything is loaded.  A protocol module whose usability depends on a
display layer being loaded goes blind in batch mode, and the dependency
points the wrong way besides."
  (let ((source (with-temp-buffer
                  (insert-file-contents
                   (expand-file-name
                    "lisp/core/che-mdp.el"
                    (locate-dominating-file
                     (or load-file-name buffer-file-name default-directory)
                     "che.el")))
                  (buffer-string))))
    (should (string-match-p "(require 'che-align)" source))
    (should-not (string-match-p "(require 'che-markdown)" source))
    (should-not (string-match-p "(require 'che-ui" source))))

(ert-deftest che-mdp-parses-with-nothing-else-loaded ()
  (should (equal '(("a" . 1)) (che-mdp-parse "- a: 1"))))

;; ------------------------------------------------------------------
;; Tool calls
;; ------------------------------------------------------------------

(require 'che-tool-caller)

(ert-deftest che-mdp-a-tool-call-can-arrive-as-mdp ()
  "With the explanation the model wanted to give, which is a comment."
  (let ((calls (che-tool-caller-parse "I will check the directory first.

- tool_call:
  - name: shell_execute
  - arguments:
    - command: pwd")))
    (should (= 1 (length calls)))
    (should (equal "shell_execute" (plist-get (car calls) :name)))
    (should (equal '(("command" . "pwd"))
                   (plist-get (car calls) :arguments)))))

(ert-deftest che-mdp-a-tool-calls-array-carries-several ()
  (let ((calls (che-tool-caller-parse "# tool_calls

- :
  - name: a
  - arguments:
    - x: 1
- :
  - name: b
  - arguments: {}")))
    (should (equal '("a" "b") (mapcar (lambda (c) (plist-get c :name))
                                      calls)))
    (should (equal '(("x" . 1)) (plist-get (car calls) :arguments)))
    (should-not (plist-get (cadr calls) :arguments))))

(ert-deftest che-mdp-a-reply-mentioning-nothing-yields-no-call ()
  "A payload that declares a call has said so; prose has not."
  (should-not (che-tool-caller-parse "Here is a summary of the changes."))
  (should-not (che-tool-caller-parse "- note: this is not a call")))

(ert-deftest che-mdp-the-json-conventions-are-translated-not-assumed ()
  "MDP keeps `false', `null', `[]' and `{}' apart, and the tool layer
inherited json.el's conventions for them."
  (should (eq :json-false (che-tool-caller--mdp-to-json :false)))
  (should-not (che-tool-caller--mdp-to-json :null))
  (should-not (che-tool-caller--mdp-to-json :empty-object))
  (should (equal '(("a" . :json-false))
                 (che-tool-caller--mdp-to-json '(("a" . :false))))))

(ert-deftest che-mdp-a-call-in-a-fenced-example-is-not-a-call ()
  "The comment rule again, and here it is a safety property: a reply
explaining how to call a tool must not call it."
  (should-not (che-tool-caller--calls-from-mdp "To do that, write:

```markdown
- tool_call:
  - name: shell_execute
  - arguments:
    - command: rm -rf /
```

But I will not run it.")))

(ert-deftest che-mdp-core-does-not-depend-on-any-display-module ()
  "The codec works without a renderer, which is what its boundary claims.

Spec 006 requires `che-mdp.el' to stay in core and to require nothing under
`lisp/ui/': a batch caller and a terminal user get the protocol without the
display layer, and `che-markdown.el' can be absent without making a parse
impossible.  The assertion is static because a runtime one would depend on what
another test happened to load first."
  (let ((source (with-temp-buffer
                  (insert-file-contents (locate-library "che-mdp"))
                  (buffer-string))))
    (should-not (string-match-p "(require 'che-ui" source))
    (should-not (string-match-p "(require 'che-mdp-view" source))
    (should-not (string-match-p "(require 'che-markdown" source))
    (should-not (string-match-p "lisp/ui" source)))
  ;; With only the codec loaded, a document still parses.
  (should-not (che-mdp-error-p (che-mdp-parse "# T\n\n- a: 1"))))

(ert-deftest che-mdp-the-limited-view-needs-no-renderer ()
  "Without the renderer the payload still reads as a document.

Spec 006 asks for exactly two things from the codec when `che-markdown.el' is
absent: comment lines must not read as structure, and tables must still line up.
Both are properties of this layer, so both are assertable here."
  (let* ((payload (concat "- mdp: \"1.0\"\n\n"
                          "这是一段注释，不是数据。\n\n"
                          "  | 名称 | 说明 |\n"
                          "  | 甲 | 短 |\n"
                          "  | 乙丙 | 较长说明 |\n"))
         (limited (che-mdp-limited-view payload))
         (lines (split-string limited "\n")))
    ;; Structure stays structure, comments are marked as comments.
    (should (seq-find (lambda (line) (string-match-p "^- mdp:" line)) lines))
    (should (seq-find (lambda (line) (string-match-p "^;; 这是一段注释" line))
                      lines))
    ;; And the table is aligned by display width, not by character count.
    (let ((table-lines (seq-filter (lambda (line) (string-match-p "|" line))
                                   lines)))
      (should (= 3 (length table-lines)))
      (let ((widths (mapcar (lambda (line)
                              (let ((columns nil) (index 0))
                                (while (< index (length line))
                                  (when (eq (aref line index) ?|)
                                    (push (che-align-width
                                           (substring line 0 index))
                                          columns))
                                  (setq index (1+ index)))
                                (nreverse columns)))
                            table-lines)))
        (should (= 1 (length (delete-dups (copy-sequence widths)))))))))

(defun che-mdp-test--fixture (name)
  "Return the MDP specification example NAME, verbatim."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name (format "tests/fixtures/%s.md" name)
                       (or (getenv "CHAT_TEST_ROOT") default-directory)))
    (buffer-string)))

;; ------------------------------------------------------------------
;; Spec section 9: the examples, verbatim
;; ------------------------------------------------------------------

(ert-deftest che-mdp-the-specifications-flat-example-parses-as-documented ()
  "The spec's 9.1 parses to its 9.2, value for value.

The examples are the specification's own, kept as fixtures rather than retyped
here, so the test cannot drift from the document it is checking."
  (let ((value (che-mdp-parse (che-mdp-test--fixture "mdp-spec-9.1"))))
    (should-not (che-mdp-error-p value))
    (should (equal "1.0" (cdr (assoc "mdp" value))))
    (should (equal "response" (cdr (assoc "type" value))))
    (should (equal "task-20260721-001" (cdr (assoc "id" value))))
    (should (equal "success" (cdr (assoc "status" value))))
    (let ((user (cdr (assoc "User" value))))
      (should (equal "张三" (cdr (assoc "name" user))))
      (should (= 28 (cdr (assoc "age" user))))
      (should (eq t (cdr (assoc "vip" user))))
      (should (= 128.5 (cdr (assoc "balance" user))))
      (should (eq che-mdp-null (cdr (assoc "avatar" user))))
      ;; A quoted number is a string, which is the whole point of the quotes.
      (should (equal "123" (cdr (assoc "nickname" user))))
      (should (equal "浙江" (cdr (assoc "province"
                                       (cdr (assoc "Address" user)))))))
    (let ((orders (cdr (assoc "Orders" value))))
      (should (= 2 (length orders)))
      (should (equal "A-1001" (cdr (assoc "order_id" (car orders)))))
      (should (= 9900 (cdr (assoc "amount" (car orders)))))
      (should (equal "refund" (cdr (assoc "status" (cadr orders)))))
      (should (equal "2026-07-03" (cdr (assoc "created_at" (cadr orders))))))
    (should (= 2 (cdr (assoc "total" (cdr (assoc "OrderSummary" value))))))))

(ert-deftest che-mdp-the-specifications-nested-example-parses-as-documented ()
  "The spec's 9.3 parses to its 9.4, three levels down and one table in."
  (let* ((value (che-mdp-parse (che-mdp-test--fixture "mdp-spec-9.3")))
         (contact (cdr (assoc "Contact" (cdr (assoc "User" value)))))
         (address (cdr (assoc "Address" contact)))
         (geo (cdr (assoc "Geo" address))))
    (should-not (che-mdp-error-p value))
    (should (equal "get_order_detail" (cdr (assoc "api" value))))
    (should (equal "A-1001" (cdr (assoc "id" (cdr (assoc "Order" value))))))
    (should (equal "138****1234" (cdr (assoc "phone" contact))))
    (should (equal "杭州" (cdr (assoc "city" address))))
    (should (= 30.2741 (cdr (assoc "lat" geo))))
    (should (= 120.1551 (cdr (assoc "lng" geo))))
    (let ((events (cdr (assoc "Events" (cdr (assoc "Logistics" value))))))
      (should (= 2 (length events)))
      (should (equal "杭州" (cdr (assoc "location" (car events)))))
      (should (equal "已揽收" (cdr (assoc "action" (car events)))))
      (should (equal "派送中" (cdr (assoc "action" (cadr events))))))))

(provide 'test-che-mdp)
;;; test-che-mdp.el ends here
