;;; test-che-message-stage.el --- Structured message staging tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'che-message-stage)

(ert-deftest che-message-stage-round-trip-preserves-identity-and-order ()
  "Serialization does not turn display order into durable identity."
  (let* ((left (che-message-stage-create "left" 7))
         (right (che-message-stage-create "right" 8))
         (loaded (che-message-stage-items-from-json
                  (che-message-stage-items-to-json (list left right)))))
    (should (equal (mapcar #'che-message-stage-item-id loaded)
                   (mapcar #'che-message-stage-item-id (list left right))))
    (should (equal (mapcar #'che-message-stage-item-original-order loaded)
                   '(7 8)))
    (should (equal (che-message-stage-texts loaded) '("left" "right")))
    (should-not (assoc 'schemaVersion
                       (car (che-message-stage-items-to-json loaded))))))

(ert-deftest che-message-stage-round-trip-preserves-typed-attachments ()
  (let* ((digest (make-string 64 ?a))
         (part (che-content-part-create
                :type 'image :attachment-id digest :name "screen.png"
                :mime-type "image/png" :size 12 :sha256 digest))
         (item (che-message-stage-create "inspect" 1 (list part)))
         (loaded (car (che-message-stage-items-from-json
                       (che-message-stage-items-to-json (list item)))))
         (loaded-part (car (che-message-stage-item-content-parts loaded))))
    (should (eq (che-content-part-type loaded-part) 'image))
    (should (equal (che-content-part-attachment-id loaded-part) digest))))

(ert-deftest che-message-stage-refuses-unstructured-string-records ()
  "The stage has one current schema and no format guessing."
  (should-error (che-message-stage-items-from-json ["one" "two"])
                :type 'che-message-stage-error))

(ert-deftest che-message-stage-edit-and-move-preserve-stable-fields ()
  "Editing and display reordering do not impersonate new input."
  (let* ((left (che-message-stage-create "left" 11))
         (right (che-message-stage-create "right" 12))
         (left-id (che-message-stage-item-id left))
         (edited (che-message-stage-edit (list left right) 1 "changed"))
         (moved (che-message-stage-move edited 1 2)))
    (should (equal (che-message-stage-texts moved) '("right" "changed")))
    (should (equal (che-message-stage-item-id (cadr moved)) left-id))
    (should (= (che-message-stage-item-original-order (cadr moved)) 11))))

(ert-deftest che-message-stage-removes-an-arbitrary-display-position ()
  (let* ((items (list (che-message-stage-create "one" 1)
                      (che-message-stage-create "two" 2)
                      (che-message-stage-create "three" 3)))
         (removed (che-message-stage-remove items 2)))
    (should (equal (che-message-stage-item-text (car removed)) "two"))
    (should (equal (che-message-stage-texts (cdr removed)) '("one" "three")))))

(ert-deftest che-message-stage-refuses-versioned-records ()
  (should-error
   (che-message-stage-item-from-json
    '((schemaVersion . 1)
      (id . "future")
      (originalOrder . 1)
      (createdAt . 1)
      (updatedAt . 1)
      (text . "future")
      (contentParts . [])
      (source . "che-ui")))
   :type 'che-message-stage-error))

;;; test-che-message-stage.el ends here
