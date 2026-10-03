;;; che-session-log-reader.el --- Bounded transcript query scan -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'che-session-log)

(defun che-session-log-reader-read (filename filters limit)
  "Return last LIMIT matching messages and total count without restoring state."
  (unless (and (integerp limit) (<= 1 limit 200)) (error "Invalid transcript query limit"))
  (let* ((attributes (file-attributes filename))
         (size (file-attribute-size attributes))
        (offset 0) (pending "") skip matches (count 0))
    (cl-labels
        ((segment (bytes final)
           (unless skip
             (setq pending (concat pending bytes))
             (when (string-match-p "\\`[ \t]*{[ \t]*\"type\"[ \t]*:[ \t]*\"\\(?:state\\|header\\)\"" pending)
               (setq skip t pending ""))
             (when (> (length pending) (* 16 1024 1024))
               (error "Transcript record exceeds query decoder bound")))
           (when final
             (unless skip
               (let ((entry (condition-case nil
                                (json-parse-string
                                 (decode-coding-string pending 'utf-8)
                                 :object-type 'hash-table :array-type 'array
                                 :null-object nil :false-object :json-false)
                              (error nil))))
                 (when (and (hash-table-p entry)
                            (equal (gethash "type" entry) "message"))
                   (setq entry (che-session--decoded-json-value entry))
                   (che-session--assert-json-keys
                    entry che-session--message-json-keys "Session message")
                   (let ((message (che-message--deserialize entry)))
                     (when (che-session-log-match-p message filters)
                       (cl-incf count)
                       (push message matches)
                       (when (> (length matches) limit)
                         (setcdr (nthcdr (1- limit) matches) nil)))))))
             (setq pending "" skip nil))))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (while (< offset size)
          (erase-buffer)
          (let ((end (min size (+ offset (* 1024 1024)))))
            (insert-file-contents-literally filename nil offset end)
            (setq offset end))
          (goto-char (point-min))
          (let ((start (point)))
            (while (search-forward "\n" nil t)
              (segment (buffer-substring-no-properties start (1- (point))) t)
              (setq start (point)))
            (when (< start (point-max))
              (segment (buffer-substring-no-properties start (point-max)) nil)))))
      (let ((after (file-attributes filename)))
        (unless (and (equal (file-attribute-inode-number attributes)
                            (file-attribute-inode-number after))
                     (equal (file-attribute-size attributes) (file-attribute-size after))
                     (equal (file-attribute-modification-time attributes)
                            (file-attribute-modification-time after)))
          (error "Transcript changed during query; retry at a stable boundary")))
      (cons (nreverse matches) count))))

(provide 'che-session-log-reader)
;;; che-session-log-reader.el ends here
