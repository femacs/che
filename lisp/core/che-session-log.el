;;; che-session-log.el --- Session self-knowledge and transcript lookup -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; A run keeps losing the early part of its own conversation: history is
;; summarized to fit the window, and what the summary left out is gone as
;; far as the run can tell.  It is not gone from disk.  The session file
;; holds every turn in full, including the parts no request carries.
;;
;; What closes that gap is not more context but knowing the record exists.
;; A run told where its transcript lives, what shape the entries have, and
;; how to filter them can go and look, which is cheaper than being given
;; everything on the chance it turns out to matter.
;;
;; The filters follow the structure the transcript already stamps, so
;; nothing new has to be written to make the file searchable.  Grouping by
;; turn is the one that matters: a question and the steps that answered it
;; belong together, and a list of messages ordered by time interleaves them
;; with whatever else happened.  A run asking "what did I conclude about
;; X" wants the turn, not the timestamp.
;;
;; Transcript queries decode messages without restoring runtime state.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'che-session)
(require 'che-transcript)

(defconst che-session-log-worker-file
  (expand-file-name "che-session-log-worker.el"
                    (file-name-directory (or load-file-name buffer-file-name))))

;; The tool forge lives a layer up and requires core modules, so it is
;; declared rather than required: registration is guarded by `fboundp' and
;; happens after both layers are loaded.
(declare-function che-tool-forge-register "che-tool-forge" (tool))
(declare-function make-che-forged-tool "che-tool-forge" (&rest slots))
(declare-function che-session-log-reader-read "che-session-log-reader" (filename filters limit))

(defcustom che-session-log-default-limit 40
  "How many entries a transcript lookup returns when no limit is given.

A lookup exists to avoid pulling the whole file into context, so it has
to have a ceiling of its own."
  :type 'integer
  :group 'che-session)

(defcustom che-session-log-content-max-chars 600
  "Longest content excerpt one looked-up entry may carry.

Tool results and file reads can be enormous, and a lookup that returns
them whole would spend more context than it saves."
  :type 'integer
  :group 'che-session)

;; ------------------------------------------------------------------
;; Locating the record
;; ------------------------------------------------------------------

(defun che-session-log-path (session)
  "Return the transcript file path for SESSION, or nil."
  (when session
    (expand-file-name (format "%s.jsonl" (che-session-id session))
                      che-session-directory)))

(defun che-session-log--time-string (time)
  "Return TIME as a readable stamp, or nil."
  (when time
    (format-time-string "%Y-%m-%dT%H:%M:%S" time)))

(defun che-session-log-self-description (session &optional terse)
  "Return the prompt block describing SESSION and its transcript.

Names the file rather than describing it in the abstract: a run that has
to guess a path will not look, and one that guesses wrong reports the
transcript as missing.

With TERSE, keep the path and the tool name and drop the explanation.
Small windows cannot afford the reasoning, and the path is the part
without which nothing else in the block can be acted on."
  (when session
    (let ((path (che-session-log-path session)))
      (if terse
          (format (concat "Session id %s. Full transcript: %s -- "
                          "read it with session_log when you are missing "
                          "something from earlier.")
                  (che-session-id session)
                  path)
      (concat
       (format "Session id %s.\n" (che-session-id session))
       (when-let ((cwd (che-session-working-directory session)))
         (format "Working directory: %s\n" cwd))
       (when-let ((root (che-session-root-directory session)))
         (format "Project root: %s\n" root))
       (format "Full transcript: %s\n" path)
       "\n"
       "That file is the complete record, including turns that were "
       "summarized out of the context you can see and work that was never "
       "sent to you at all. If you find you are missing something from "
       "earlier -- what was decided, what a tool returned, what you already "
       "tried -- read it rather than asking again or guessing.\n"
       "\n"
       "It is JSONL, one entry per line. Message entries carry role, "
       "content, timestamp, toolCalls and a metadata object "
       "holding turn, step, category and work. Use the session_log tool to "
       "filter it by turn, category, work or time; it groups a question "
       "with the steps that answered it, which reading the file by hand "
       "does not.")))))

;; ------------------------------------------------------------------
;; Filtering
;; ------------------------------------------------------------------

(defun che-session-log--normalize-time (value)
  "Return VALUE as an Emacs time value, or nil.

Accepts a time value or an ISO-like string, since a caller may hand over
either a parsed timestamp or the text a model typed."
  (cond
   ((null value) nil)
   ((consp value) value)
   ((stringp value)
    (ignore-errors
      (encode-time (parse-time-string value))))
   (t nil)))

(defun che-session-log--symbol (value)
  "Return VALUE as a symbol, or nil."
  (cond
   ((null value) nil)
   ((symbolp value) value)
   ((stringp value) (intern value))
   (t nil)))

(defun che-session-log-match-p (message filters)
  "Return non-nil when MESSAGE satisfies FILTERS.

FILTERS is a plist of `:turn', `:category', `:work', `:role', `:since',
`:until' and `:text'."
  (let ((turn (plist-get filters :turn))
        (category (che-session-log--symbol (plist-get filters :category)))
        (work (che-session-log--symbol (plist-get filters :work)))
        (role (let ((value (plist-get filters :role)))
                (if (and (stringp value) (not (string-prefix-p ":" value)))
                    (intern (concat ":" value))
                  (che-session-log--symbol value))))
        (since (che-session-log--normalize-time (plist-get filters :since)))
        (until (che-session-log--normalize-time (plist-get filters :until)))
        (text (plist-get filters :text))
        (stamp (che-message-timestamp message)))
    (and (or (null turn) (equal turn (che-transcript-turn message)))
         (or (null category) (eq category (che-transcript-category message)))
         (or (null work) (eq work (che-transcript-work message)))
         (or (null role) (eq role (che-message-role message)))
         (or (null since) (null stamp) (time-less-p since stamp))
         (or (null until) (null stamp) (time-less-p stamp until))
         (or (null text)
             (string-empty-p text)
             (string-match-p (regexp-quote text)
                             (or (che-message-content message) ""))))))

(defun che-session-log-filter (messages filters)
  "Return the entries of MESSAGES matching FILTERS."
  (cl-remove-if-not
   (lambda (message)
     (and (che-message-p message)
          (che-session-log-match-p message filters)))
   messages))

;; ------------------------------------------------------------------
;; Rendering
;; ------------------------------------------------------------------

(defun che-session-log--excerpt (text)
  "Return TEXT shortened to one readable excerpt."
  (let ((clean (string-trim (replace-regexp-in-string
                             "[\n\r\t ]+" " " (or text "")))))
    (if (> (length clean) che-session-log-content-max-chars)
        (concat (substring clean 0 che-session-log-content-max-chars)
                " ...[truncated]")
      clean)))

(defun che-session-log--render-message (message)
  "Return one line describing MESSAGE."
  (let ((step (che-transcript-step message))
        (category (che-transcript-category message))
        (work (che-transcript-work message))
        (stamp (che-session-log--time-string
                (che-message-timestamp message))))
    (concat
     (format "  %s%s%s"
             (if step (format "step %s " step) "")
             (or work category)
             (if stamp (format " @%s" stamp) ""))
     "\n"
     (when-let ((reasoning (che-transcript-reasoning message)))
       (format "    thinking: %s\n" (che-session-log--excerpt reasoning)))
     (when-let ((content (che-message-content message)))
       (unless (string-blank-p content)
         (format "    %s\n" (che-session-log--excerpt content))))
     (mapconcat
      (lambda (call)
        (format "    call: %s\n" (che-transcript-tool-call-label call)))
      (che-message-tool-calls message) ""))))

(defun che-session-log-render-turns (turns)
  "Return TURNS as text, one block per turn.

A turn is kept whole on purpose.  The question, the steps and the answer
are one unit of meaning, and splitting them into a time-ordered list is
what makes a transcript unreadable."
  (mapconcat
   (lambda (turn)
     (concat
      (format "=== turn %s ===\n" (or (plist-get turn :turn) "?"))
      (when-let ((question (plist-get turn :question)))
        (format "question: %s\n"
                (che-session-log--excerpt
                 (che-message-content question))))
      ;; A step record holds its own message list, so the steps are
      ;; walked rather than flattened blindly: the step number is part of
      ;; what makes the block readable.
      (mapconcat
       (lambda (step)
         (mapconcat #'che-session-log--render-message
                    (plist-get step :messages) ""))
       (plist-get turn :steps) "")
      (when-let ((answer (plist-get turn :answer)))
        (format "answer: %s\n"
                (che-session-log--excerpt
                 (che-message-content answer))))))
   turns "\n"))

;; ------------------------------------------------------------------
;; Lookup
;; ------------------------------------------------------------------

(defun che-session-log--render-query (matched count limit grouped)
  "Render chronological MATCHED messages from COUNT matches under LIMIT."
  (cond
   ((null matched) "No entries matched.")
   ((eq grouped :false)
    (mapconcat #'che-session-log--render-message matched ""))
   (t
    (let (classified unclassified)
      (dolist (message matched)
        (if (and (che-transcript-turn message)
                 (che-transcript-category message)
                 (or (memq (che-transcript-category message) '(user ai-final))
                     (che-transcript-step message)))
            (push message classified)
          (push message unclassified)))
      (concat
       (format "%d of %d entries matched%s.\n\n"
               (length matched) count
               (if (> count limit) (format " (showing the last %d)" limit) ""))
       (che-session-log-render-turns (che-transcript-turns (nreverse classified)))
       (when unclassified
         (concat "\nUnclassified records: missing producer classification; no turn inferred.\n"
                 (mapconcat
                  (lambda (message)
                    (concat (format "id: %s; role: %s\n" (che-message-id message)
                                    (che-message-role message))
                            (che-session-log--render-message message)))
                  (nreverse unclassified) ""))))))))

(defun che-session-log-lookup (args)
  "Read this session's transcript from disk under ARGS.

ARGS is a plist accepting `:session-id', the filters understood by
`che-session-log-match-p', `:limit', and `:grouped'.  Grouping is the
default because a question and its steps are one unit."
  (let* ((session-id (or (plist-get args :session-id)
                         (and (boundp 'che--current-session)
                              che--current-session
                              (che-session-id che--current-session))))
         (filename (and session-id
                        (string-match-p "\\`[A-Za-z0-9_-]+\\'" session-id)
                        (expand-file-name (concat session-id ".jsonl") che-session-directory))))
    (cond
     ((null session-id) "No session id given and no current session.")
     ((or (null filename) (not (file-exists-p filename)))
      (format "No transcript found for session %s."
                             session-id))
     (t
      (let* ((limit (or (plist-get args :limit)
                        che-session-log-default-limit))
             (query (progn
                      (require 'che-session-log-reader)
                      (che-session-log-reader-read filename args limit))))
        (che-session-log--render-query (car query) (cdr query) limit
                                       (plist-get args :grouped)))))))

(defun che-session-log-tool
    (&optional turn category work role since until text limit session-id)
  "Tool entry point for reading this session's transcript.

The arguments are positional and their order matches the `:parameters'
declared below, because the caller converts a tool call's arguments into
an argv list in that order."
  (che-session-log-lookup
   (list :turn turn :category category :work work :role role
         :since since :until until :text text :limit limit
         :session-id session-id)))

(defun che-session-log-read-async (argv success failure)
  "Query ARGV in one owned child without restoring state in the parent."
  (let ((session-id (or (nth 8 argv)
                        (and (boundp 'che--current-session) che--current-session
                             (che-session-id che--current-session))))
        process stderr timer chunks done (bytes 0))
    (cl-labels
        ((retire ()
           (when (timerp timer) (cancel-timer timer))
           (when (and (processp process) (process-live-p process)) (delete-process process))
           (when (and (processp stderr) (process-live-p stderr)) (delete-process stderr))
           (setq chunks nil))
         (finish (value reason)
           (unless done
             (setq done t) (retire)
             (if value (funcall success value) (funcall failure reason))))
         (settle (worker)
           (condition-case nil
               (let ((row (json-parse-string (apply #'concat (nreverse chunks))
                                             :object-type 'alist)))
                 (unless (and (eq 0 (process-exit-status worker))
                              (equal "ok" (alist-get 'status row))
                              (stringp (alist-get 'result row)))
                   (error "Invalid transcript query output"))
                 (finish (alist-get 'result row) nil))
             (error (finish nil "Transcript query failed; runtime state was not restored")))))
      (condition-case nil
          (let* ((limit (or (nth 7 argv) che-session-log-default-limit))
                 (filters (list :turn (nth 0 argv) :category (nth 1 argv)
                                :work (nth 2 argv) :role (nth 3 argv)
                                :since (nth 4 argv) :until (nth 5 argv)
                                :text (nth 6 argv) :limit limit :session-id session-id))
                 (input (prin1-to-string
                         (list :directory che-session-directory
                               :excerpt che-session-log-content-max-chars
                               :filters filters))))
            (unless (and (listp argv) (<= (length argv) 9)
                         (stringp session-id)
                         (string-match-p "\\`[A-Za-z0-9_-]+\\'" session-id)
                         (integerp limit) (<= 1 limit 200)
                         (<= (string-bytes input) 16384))
              (error "Invalid transcript query arguments"))
            (setq stderr (make-pipe-process :name "che-transcript-stderr" :noquery t :filter #'ignore))
            (setq process
                  (make-process
                   :name "che-transcript-query" :noquery t :connection-type 'pipe
                   :coding 'utf-8-unix :stderr stderr
                   :command (list (expand-file-name invocation-name invocation-directory)
                                  "-Q" "--batch" "-l" che-session-log-worker-file
                                  "--che-session-log-worker")
                   :filter (lambda (_worker chunk)
                             (unless done
                               (cl-incf bytes (string-bytes chunk))
                               (if (> bytes 262144) (finish nil "Transcript query output exceeds bound")
                                 (push chunk chunks))))
                   :sentinel (lambda (worker _event)
                               (when (and (not done) (memq (process-status worker) '(exit signal)))
                                 (settle worker)))))
            (process-send-string process input)
            (process-send-eof process)
            (unless done
              (setq timer (run-at-time 60 nil
                                       (lambda () (finish nil "Transcript query timed out"))))))
        (error (finish nil "Transcript query arguments or worker startup failed")))
      (list :cancel (lambda () (unless done (setq done t) (retire)))))))

;;;###autoload
(defun che-session-log-register-tools ()
  "Register the transcript lookup tool."
  (when (fboundp 'che-tool-forge-register)
    (che-tool-forge-register
     (make-che-forged-tool
      :id 'session_log
      :name "Session Log"
      :description
      (concat "Query this session's own transcript asynchronously without restoring runtime state, including "
              "turns that were summarized out of the current context. "
              "Filter by turn, category (user, ai-progress, ai-final, "
              "command-reply, shell-output, system-detail), work "
              "(thinking, tool-call, tool-result, message), role, a time "
              "range, or a literal text match. Results are grouped by "
              "turn so a question stays with the steps that answered it.")
      :language 'elisp
      :parameters
      '((:name "turn" :type "integer" :required nil)
        (:name "category" :type "string" :required nil)
        (:name "work" :type "string" :required nil)
        (:name "role" :type "string" :required nil
         :enum ("user" "assistant" "system" "tool"))
        (:name "since" :type "string" :required nil)
        (:name "until" :type "string" :required nil)
        (:name "text" :type "string" :required nil)
        (:name "limit" :type "integer" :required nil)
        (:name "session_id" :type "string" :required nil))
      :owner 'session-log
      :sensitivity 'project
      :effects '(read)
      :compiled-function #'che-session-log-tool
      :async-function #'che-session-log-read-async
      :is-active t
      :usage-count 0))))

(provide 'che-session-log)
;;; che-session-log.el ends here
